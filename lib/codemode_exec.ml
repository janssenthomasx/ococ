(* Code Mode JS executor, aligned with the original semantics:
   - packages/codemode/src/codemode/codemode.ts (compile, execute,
     Result Success/Failure, limits, session eval/suspend/save)
   - packages/codemode/src/codemode/tool-runtime.ts (tools tree,
     search, UnknownTool diagnostics, maxToolCalls)
   - packages/core/src/codemode/tool.ts (execute tool, mode,
     input blocks, result formatting via Codemode.format_result)
   - packages/core/src/codemode/repl.ts (persistent bindings,
     redeclarable top-level declarations)
   - packages/core/src/codemode/job.ts (background jobs, wait,
     backgrounded notice) and snapshots.ts (save/restore state)
   - packages/core/src/codemode/agents.ts (agent/agent.start/llm)
   The original runs programs in the psychoscript confined
   interpreter; here a Bun/Node subprocess host runs them in a vm
   context whose guest-visible functions, promises, errors and
   objects are all context-realm (only JSON strings cross the host
   bridge closure), reverse-calling this process over NDJSON for
   tools/search/agent/llm/fetch. Suspend/resume is journal replay:
   completed calls return recorded outcomes, queued idempotent
   calls rerun with the same key, started durable calls reconnect
   through wait(data); limits and active time carry across resumes.
   Remaining confinement gaps: replay re-executes the program (a
   non-deterministic program can diverge; Math.random is seeded per
   run), so a host function inside a journaled result is recreated
   by replay instead of becoming LostNative (functions saved in
   repl bindings do become LostNative placeholders, and per-function
   snapshot hooks encode/decode journaled extension results). The
   cli wires durable shell/agent phases and plugin execute hooks
   into the execute host (ensure_codemode); program suspend from
   the cli surface remains unwired. *)

(* ---------- diagnostics / result (codemode.ts Result) ---------- *)

type diagnostic = {
  kind : string;
  message : string;
  line : int option;
  column : int option;
  suggestions : string list;
}

let diagnostic ?line ?column ?(suggestions = []) kind message =
  { kind; message; line; column; suggestions }

type tool_call_record = { name : string; status : string; input : Message.json option }

type outcome =
  | Success of {
      value : Message.json;
      warnings : diagnostic list;
      logs : string list;
      truncated : bool;
      tool_calls : tool_call_record list;
    }
  | Failure of {
      error : diagnostic;
      logs : string list;
      truncated : bool;
      tool_calls : tool_call_record list;
    }

(* diffs.ts collector: changes a program made, in order, capped at
   MAX_FILES entries and MAX_PATCH_BYTES of patch text (past the
   budget an entry keeps only its counts). *)
type diff_entry = {
  file : string;
  status : string;
  additions : int option;
  deletions : int option;
  patch : string option;
}

let diff_max_files = 50
let diff_max_patch_bytes = 200_000

type diff_collector = {
  mutable diff_entries : diff_entry list;
  mutable diff_budget : int;
  diff_mutex : Mutex.t;
  (* diffs.ts make(changed): reports the changes recorded so far,
     as the program runs (tool.ts publish: progress metadata
     {toolCalls, files?}, at most one per 100 ms). The callback
     receives the files snapshot and the live tool-call rows. *)
  mutable diff_changed :
    (diff_entry list -> tool_call_record list -> unit) option;
  (* Live rows of the run owning this collector, installed by
     execute/run_program_started where the host is known. *)
  mutable diff_calls : (unit -> tool_call_record list) option;
  (* tool.ts shown.chars: row input/metadata budget across a run *)
  mutable diff_shown : int;
}

let make_diff_collector ?on_changed () =
  {
    diff_entries = [];
    diff_budget = diff_max_patch_bytes;
    diff_mutex = Mutex.create ();
    diff_changed = on_changed;
    diff_calls = None;
    diff_shown = 0;
  }

let set_diff_changed collector on_changed =
  collector.diff_changed <- on_changed

let diff_snapshot collector =
  Mutex.lock collector.diff_mutex;
  let entries = collector.diff_entries in
  Mutex.unlock collector.diff_mutex;
  entries

let notify_diff_changed collector =
  match collector.diff_changed with
  | None -> ()
  | Some changed ->
      let calls =
        match collector.diff_calls with
        | Some provider -> (try provider () with _ -> [])
        | None -> []
      in
      (try changed (diff_snapshot collector) calls with _ -> ())

let record_diff_quiet collector entry =
  Mutex.lock collector.diff_mutex;
  (if List.length collector.diff_entries < diff_max_files then
     let entry =
       match entry.patch with
       | Some patch when String.length patch > collector.diff_budget ->
           { entry with patch = None }
       | Some patch ->
           collector.diff_budget <-
             collector.diff_budget - String.length patch;
           entry
       | None -> entry
     in
     collector.diff_entries <- collector.diff_entries @ [ entry ]);
  Mutex.unlock collector.diff_mutex

(* diffs.ts record: the change is kept, then [changed] runs even
   when the entry itself was dropped past MAX_FILES. *)
let record_diff collector entry =
  record_diff_quiet collector entry;
  notify_diff_changed collector

(* diffs.ts around: every change an inner call made is recorded,
   then [changed] runs once when there was at least one. *)
let record_diffs collector entries =
  List.iter (record_diff_quiet collector) entries;
  if entries <> [] then notify_diff_changed collector

let diff_files collector = diff_snapshot collector

(* diffs.ts State: saved with a suspended run, restored on resume. *)
let diff_state collector =
  (collector.diff_entries, collector.diff_budget)

let restore_diff_collector (entries, budget) =
  {
    diff_entries = entries;
    diff_budget = budget;
    diff_mutex = Mutex.create ();
    diff_changed = None;
    diff_calls = None;
    diff_shown = 0;
  }

(* Per-job collector binding: each execute run/job owns its
   collector; inner tool changes record into the collector of the
   thread running that job, so concurrent jobs on one host never
   mix files. *)
let thread_collectors : (int, diff_collector) Hashtbl.t = Hashtbl.create 16
let thread_collectors_mutex = Mutex.create ()

let with_collector collector f =
  let self = Thread.id (Thread.self ()) in
  Mutex.lock thread_collectors_mutex;
  let previous = Hashtbl.find_opt thread_collectors self in
  Hashtbl.replace thread_collectors self collector;
  Mutex.unlock thread_collectors_mutex;
  Fun.protect
    ~finally:(fun () ->
      Mutex.lock thread_collectors_mutex;
      (match previous with
       | Some collector -> Hashtbl.replace thread_collectors self collector
       | None -> Hashtbl.remove thread_collectors self);
      Mutex.unlock thread_collectors_mutex)
    f

let current_collector () =
  Mutex.lock thread_collectors_mutex;
  let found =
    Hashtbl.find_opt thread_collectors (Thread.id (Thread.self ()))
  in
  Mutex.unlock thread_collectors_mutex;
  found

let diff_entry_json entry =
  Message.Object
    ([ ("file", Message.String entry.file);
       ("status", Message.String entry.status) ]
    @ (match entry.additions with
       | Some n -> [ ("additions", Message.Int n) ]
       | None -> [])
    @ (match entry.deletions with
       | Some n -> [ ("deletions", Message.Int n) ]
       | None -> [])
    @ match entry.patch with
      | Some patch -> [ ("patch", Message.String patch) ]
      | None -> [])

(* file-mutation.ts withLock: the process-global File_mutation
   lock, shared with the edit/write/patch tools. *)
let with_mutation_lock path f = File_mutation.with_path path f

type limits = {
  timeout_ms : int option;
  max_tool_calls : int option;
  max_output_bytes : int option;
}

let no_limits = { timeout_ms = None; max_tool_calls = None; max_output_bytes = None }

let validate_limits limits =
  let check name value minimum =
    match value with
    | Some v when v < minimum ->
        invalid_arg
          (Printf.sprintf "%s must be a safe integer greater than or equal to %d."
             name minimum)
    | _ -> ()
  in
  check "timeoutMs" limits.timeout_ms 1;
  check "maxToolCalls" limits.max_tool_calls 0;
  check "maxOutputBytes" limits.max_output_bytes 0

(* ---------- tools / search (tool-runtime.ts) ---------- *)

type tool_entry = {
  path : string; (* dotted canonical path *)
  description : string;
  signature : string;
  freeform : bool;
  (* Searchable parameter names (tool-runtime inputProperties) *)
  parameters : string list;
  (* Enclosing namespace descriptions, outermost first *)
  namespace_description : string list;
  input_schema : Message.json option;
  output_schema : Message.json option;
  (* codemode:{pinned:true}: the catalog lists it with a signature
     (codemode/catalog.ts) *)
  pinned : bool;
}

(* Build an entry; the signature is generated from the input/output
   JSON Schemas (tool-schema describeTool) unless given. *)
let entry ~path ~description ?(signature = "") ?(freeform = false)
    ?parameters ?(namespace_description = []) ?input_schema ?output_schema
    ?(pinned = false) () =
  let parameters =
    match parameters with
    | Some parameters -> parameters
    | None -> (
        match input_schema with
        | Some schema ->
            List.map
              (fun (property : Codemode_schema.input_property) -> property.name)
              (Codemode_schema.input_properties schema)
        | None -> [])
  in
  let signature =
    if signature <> "" then signature
    else
      Codemode_schema.signature ~path ~freeform
        ~input:(Option.value input_schema ~default:(Message.Object []))
        ~output:output_schema
  in
  {
    path;
    description;
    signature;
    freeform;
    parameters;
    namespace_description;
    input_schema;
    output_schema;
    pinned;
  }

type agents_handler = {
  agent : Message.json list -> (Message.json, string) result;
  llm : Message.json list -> (Message.json, string) result;
  agent_start : Message.json list -> (Message.json, string) result;
  worker : string -> Message.json list -> (Message.json, string) result;
}

type handler = {
  (* path -> input -> output; Error diagnostic is ToolFailure unless
     the handler sets another kind *)
  call_tool : string -> Message.json -> (Message.json, diagnostic) result;
  agents : agents_handler option;
}

(* ---------- call hooks (tool-runtime.ts Hooks) ----------

   Hooks surround every call the program makes into the host.
   [before] fires once per logical call: its key is recorded in the
   saved state only once [before] succeeds, so an idempotent call
   rerun on resume does not fire it twice, and a failing [before]
   denies the call (the host function is never called, [after] does
   not fire). [after] fires once with how the call ended, including
   interrupted; a suspend detaching an idempotent or durable call
   does not fire it, the resumed call settles it instead. *)
type call_result =
  | Success_result of Message.json
  | Failure_result of diagnostic
  | Interrupted_result

type tool_invocation = { name : string; input : Message.json; key : string }

type extension_invocation = {
  extension : string;
  name : string;
  args : Message.json list;
  key : string;
}

type hooks = {
  tool_before : (tool_invocation -> (unit, string) result) option;
  tool_after : (tool_invocation -> call_result -> unit) option;
  extension_before : (extension_invocation -> (unit, string) result) option;
  extension_after : (extension_invocation -> call_result -> unit) option;
}

let no_hooks =
  {
    tool_before = None;
    tool_after = None;
    extension_before = None;
    extension_after = None;
  }

(* Per-function snapshot hooks (Host.fn snapshot): [encode] receives
   a value the extension global returned and gives plain data saved
   with the suspended state; on resume [decode] receives that data
   once per value and returns the restored value. A suspend fails
   (and the run continues) when encode throws or gives non-plain
   data; a state holding a hooked value resumes only in a runtime
   whose globals of the same names also have snapshot hooks. *)
type snapshot_encode_error =
  | Encode_threw of string
  | Encode_non_plain of string (* "undefined" / "a Date" / "a function" *)

type snapshot_hook = {
  encode : Message.json -> (Message.json, snapshot_encode_error) result;
  decode : Message.json -> (Message.json, string) result;
}

(* agent() as a durable call (agents.ts Host.durableFn): [start]
   creates the child session and returns its AgentData JSON
   ({childSessionID}), [wait] reconnects to it for the result
   (again after a resume), [cancel] only runs when the run is
   aborted for real, never when it is suspended. *)
type agent_durable = {
  agent_start :
    Message.json list -> (Message.json, diagnostic) result;
  agent_wait :
    Message.json -> Message.json list -> (Message.json, diagnostic) result;
  agent_cancel : Message.json -> unit;
}
(* ---------- suspend / resume (codemode.ts Program) ----------

   A tool call is plain (a suspend is refused while it runs),
   idempotent (interrupted on suspend, rerun on resume with the same
   key, not double-counted against maxToolCalls), or durable (start
   blocks suspend; once started, wait(data) reconnects on resume and
   cancel(data) runs on a real interrupt or program end, never on
   suspend). Extension globals follow the same rules: llm() is
   idempotent, fetch GET/HEAD is idempotent, search/agent/agent.start
   and other fetch methods block. *)
type durable_phases = {
  start : key:string -> Message.json -> (Message.json, diagnostic) result;
  wait : key:string -> Message.json -> (Message.json, diagnostic) result;
  cancel : Message.json -> unit;
}

type call_kind = Plain | Idempotent | Durable of durable_phases

(* SuspendError: running names each blocking call by key and path
   (tools.x.y, search, fetch). *)
type suspend_error = { message : string; running : (string * string) list }

(* SnapshotError: a saved state this runtime cannot resume. *)
type snapshot_error = { message : string }

(* The build a saved state is pinned to; another build refuses it. *)
let snapshot_build = "ocaml-codemode/1"
let run_state_format = "run-state/1"
let snapshot_max_bytes = 64 * 1024 * 1024


let default_search_limit = 10

(* Field-weighted BM25 (tool-runtime.ts): k1 1.2, b 0.75, brevity
   boost on the tool name, 4+ letter prefix matches at 0.3. *)
let field_weights =
  [
    ("name", 3.);
    ("namespace", 2.);
    ("description", 1.);
    ("namespaceDescription", 0.4);
    ("parameters", 0.3);
  ]

let k1 = 1.2
let length_normalization = 0.75
let brevity_boost = 0.5
let prefix_weight = 0.3

let is_ascii text =
  let rec go i =
    i >= String.length text || (Char.code text.[i] < 128 && go (i + 1))
  in
  go 0

(* splitWords: camel-case boundaries, lowercase, non-alphanumeric
   splits. Non-ASCII keeps its letters (UTF-8 bytes stay inside
   words); the original's Intl.Segmenter script splitting is
   approximated by punctuation/space boundaries. *)
let split_words text =
  let spaced = Buffer.create (String.length text + 8) in
  String.iteri
    (fun i c ->
      if
        i > 0
        && ((text.[i - 1] >= 'a' && text.[i - 1] <= 'z')
           || (text.[i - 1] >= '0' && text.[i - 1] <= '9'))
        && c >= 'A' && c <= 'Z'
      then Buffer.add_char spaced ' ';
      Buffer.add_char spaced (Char.lowercase_ascii c))
    text;
  let lower = Buffer.contents spaced in
  let words = ref [] in
  let buf = Buffer.create 16 in
  let flush () =
    if Buffer.length buf > 0 then (
      words := Buffer.contents buf :: !words;
      Buffer.clear buf)
  in
  String.iter
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || Char.code c >= 128
      then Buffer.add_char buf c
      else flush ())
    lower;
  flush ();
  List.rev !words

let ends_with text suffix =
  String.length text >= String.length suffix
  && String.sub text (String.length text - String.length suffix)
       (String.length suffix)
     = suffix

(* Plural endings only: settings -> setting, statuses -> status,
   vms -> vm. *)
let stem word =
  let len = String.length word in
  if len > 4 && ends_with word "ies" then String.sub word 0 (len - 3) ^ "y"
  else if
    len > 4
    && List.exists (ends_with word) [ "sses"; "shes"; "ches"; "xes"; "zes"; "uses" ]
  then String.sub word 0 (len - 2)
  else if
    len > 2 && ends_with word "s"
    && not (List.exists (ends_with word) [ "ss"; "us"; "is" ])
  then String.sub word 0 (len - 1)
  else word

(* searchWords: split words plus each camelCase word whole. *)
let search_words text =
  let camel_whole =
    let words = ref [] in
    let buf = Buffer.create 16 in
    let flush () =
      let word = Buffer.contents buf in
      Buffer.clear buf;
      let has_boundary =
        let rec go i =
          i + 1 < String.length word
          &&
          (((word.[i] >= 'a' && word.[i] <= 'z')
           || (word.[i] >= '0' && word.[i] <= '9'))
           && word.[i + 1] >= 'A' && word.[i + 1] <= 'Z'
          || go (i + 1))
        in
        go 0
      in
      if has_boundary then words := String.lowercase_ascii word :: !words
    in
    String.iter
      (fun c ->
        if
          (c >= 'a' && c <= 'z')
          || (c >= 'A' && c <= 'Z')
          || (c >= '0' && c <= '9')
        then Buffer.add_char buf c
        else flush ())
      text;
    flush ();
    List.rev !words
  in
  List.map stem (split_words text @ camel_whole)

type search_entry = {
  entry : tool_entry;
  position : int;
  name_length : int;
  fields : (string * string list) list; (* field -> stemmed words *)
}

let search_entries entries =
  entries
  |> List.sort (fun a b -> String.compare a.path b.path)
  |> List.mapi (fun position entry ->
         let segments = String.split_on_char '.' entry.path in
         let name =
           match List.rev segments with last :: _ -> last | [] -> ""
         in
         let namespace =
           match List.rev segments with
           | _ :: rest -> List.rev rest
           | [] -> []
         in
         let words_of texts = List.concat_map search_words texts in
         {
           entry;
           position;
           name_length = List.length (split_words name);
           fields =
             [
               ("namespace", words_of namespace);
               ("name", words_of [ name ]);
               ("description", words_of [ entry.description ]);
               ("parameters", words_of entry.parameters);
               ( "namespaceDescription",
                 words_of entry.namespace_description );
             ];
         })

type word_index = {
  postings : (string, (int * float) list) Hashtbl.t;
  documents : int;
  words : string array; (* sorted, for prefix matching *)
}

let build_word_index index =
  let documents = List.length index in
  let average_length field =
    let total =
      List.fold_left
        (fun sum entry ->
          sum + List.length (List.assoc field entry.fields))
        0 index
    in
    let average = float_of_int total /. float_of_int (max 1 documents) in
    if average = 0. then 1. else average
  in
  let postings = Hashtbl.create 256 in
  List.iter
    (fun entry ->
      let weights = Hashtbl.create 32 in
      List.iter
        (fun (field, field_weight) ->
          let words = List.assoc field entry.fields in
          let weight =
            field_weight
            /. (1. -. length_normalization
               +. (length_normalization *. float_of_int (List.length words)
                  /. average_length field))
          in
          List.iter
            (fun word ->
              let current =
                Option.value (Hashtbl.find_opt weights word) ~default:0.
              in
              Hashtbl.replace weights word (current +. weight))
            words)
        field_weights;
      Hashtbl.iter
        (fun word weight ->
          let current =
            Option.value (Hashtbl.find_opt postings word) ~default:[]
          in
          Hashtbl.replace postings word
            (current @ [ (entry.position, weight) ]))
        weights)
    index;
  let words =
    Hashtbl.fold (fun word _ acc -> word :: acc) postings []
    |> List.sort String.compare |> Array.of_list
  in
  { postings; documents; words }

(* Indexed words longer than a 4+ letter query word that start with it *)
let prefix_matches index term =
  if String.length term < 4 then []
  else
    let words = index.words in
    let low = ref 0 in
    let high = ref (Array.length words) in
    while !low < !high do
      let middle = (!low + !high) / 2 in
      if words.(middle) < term then low := middle + 1 else high := middle
    done;
    let matches = ref [] in
    let i = ref !low in
    while
      !i < Array.length words
      && String.length words.(!i) >= String.length term
      && String.sub words.(!i) 0 (String.length term) = term
    do
      if words.(!i) <> term then
        matches := (words.(!i), prefix_weight) :: !matches;
      incr i
    done;
    List.rev !matches

let rank index scoped query =
  let terms = search_words query in
  if terms = [] then
    List.sort
      (fun a b -> String.compare a.entry.path b.entry.path)
      scoped
  else
    let words = build_word_index index in
    let allowed =
      if scoped == index then None
      else Some (List.map (fun entry -> entry.position) scoped)
    in
    let scores = Hashtbl.create 64 in
    List.iter
      (fun term ->
        (* Each tool counts a query word once, through its best match *)
        let best = Hashtbl.create 64 in
        List.iter
          (fun (word, factor) ->
            match Hashtbl.find_opt words.postings word with
            | None -> ()
            | Some posting ->
                let df = float_of_int (List.length posting) in
                let idf =
                  log
                    (1.
                    +. (float_of_int words.documents -. df +. 0.5)
                       /. (df +. 0.5))
                in
                List.iter
                  (fun (position, weight) ->
                    if
                      match allowed with
                      | None -> true
                      | Some positions -> List.mem position positions
                    then
                      let score =
                        factor *. idf *. weight *. (k1 +. 1.)
                        /. (weight +. k1)
                      in
                      let current =
                        Option.value (Hashtbl.find_opt best position)
                          ~default:0.
                      in
                      if score > current then
                        Hashtbl.replace best position score)
                  posting)
          ((term, 1.) :: prefix_matches words term);
        Hashtbl.iter
          (fun position score ->
            let current =
              Option.value (Hashtbl.find_opt scores position) ~default:0.
            in
            Hashtbl.replace scores position (current +. score))
          best)
      terms;
    Hashtbl.fold (fun position score acc -> (position, score) :: acc) scores []
    |> List.map (fun (position, score) ->
           let entry = List.nth index position in
           ( entry,
             score
             *. (1.
                +. brevity_boost
                   /. float_of_int (max 1 entry.name_length)) ))
    |> List.sort (fun (a, score_a) (b, score_b) ->
           if score_a <> score_b then compare score_b score_a
           else String.compare a.entry.path b.entry.path)
    |> List.map fst

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

(* makeSearchTool: exact path/expression lookup, namespace scope,
   ranked slice with remaining/next *)
let search entries input =
  let field name =
    match input with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  let query, namespace, limit, offset =
    match input with
    | Message.String q -> (q, None, default_search_limit, 0)
    | _ ->
        ( (match field "query" with Some (Message.String q) -> q | _ -> ""),
          (match field "namespace" with Some (Message.String n) -> Some n | _ -> None),
          (match field "limit" with Some (Message.Int n) -> n | _ -> default_search_limit),
          match field "offset" with Some (Message.Int n) -> n | _ -> 0 )
  in
  let namespace =
    match namespace with
    | Some ns
      when not (List.exists (fun e -> starts_with e.path "tools.") entries) ->
        if ns = "tools" then None
        else if starts_with ns "tools." then
          Some (String.sub ns 6 (String.length ns - 6))
        else Some ns
    | other -> other
  in
  let index = search_entries entries in
  let in_scope entry =
    match namespace with
    | None -> true
    | Some ns -> entry.path = ns || starts_with entry.path (ns ^ ".")
  in
  let scoped =
    if namespace = None then index
    else List.filter (fun entry -> in_scope entry.entry) index
  in
  let trimmed = Codemode.trim query in
  let path_query =
    if starts_with trimmed "tools." then
      String.sub trimmed 6 (String.length trimmed - 6)
    else trimmed
  in
  let item entry =
    Message.Object
      [
        ("path", Message.String (Codemode.tool_expression entry.path));
        ("signature", Message.String entry.signature);
        ("description", Message.String entry.description);
      ]
  in
  let exact =
    if path_query = "" then None
    else
      index
      |> List.filter (fun candidate ->
             in_scope candidate.entry
             && (candidate.entry.path = path_query
                || Codemode.tool_expression candidate.entry.path = trimmed))
      |> List.sort (fun a b -> compare a.position b.position)
      |> (function first :: _ -> Some first.entry | [] -> None)
  in
  match exact with
  | Some entry ->
      Message.Object
        [
          ("items", Message.Array [ item entry ]);
          ("remaining", Message.Int 0);
          ("next", Message.Null);
        ]
  | None ->
      let ranked = rank index scoped path_query in
      let total = List.length ranked in
      let slice =
        ranked
        |> List.filteri (fun i _ -> i >= offset && i < offset + limit)
      in
      let remaining = max 0 (total - offset - List.length slice) in
      Message.Object
        [
          ("items", Message.Array (List.map (fun e -> item e.entry) slice));
          ("remaining", Message.Int remaining);
          ( "next",
            if remaining > 0 then
              Message.Object [ ("offset", Message.Int (offset + List.length slice)) ]
            else Message.Null );
        ]

(* Intl.ListFormat("en", { type: "disjunction" }) *)
let disjunction items =
  match items with
  | [] -> ""
  | [ only ] -> only
  | [ first; second ] -> first ^ " or " ^ second
  | _ ->
      let rec go = function
        | [ last ] -> "or " ^ last
        | item :: rest -> item ^ ", " ^ go rest
        | [] -> ""
      in
      go items

(* missError *)
let unknown_tool entries name =
  let segments = String.split_on_char '.' name in
  let index = search_entries entries in
  let is_namespace =
    List.exists (fun e -> starts_with e.path (name ^ ".")) entries
  in
  if is_namespace then
    let under =
      List.filter
        (fun e -> starts_with e.entry.path (name ^ "."))
        index
    in
    let ranked =
      rank index under
        (match List.rev segments with last :: _ -> last | [] -> "")
    in
    let shown =
      (ranked
      @ List.filter
          (fun e -> not (List.mem e ranked))
          under)
      |> List.filteri (fun i _ -> i < 3)
      |> List.map (fun e -> Codemode.tool_expression e.entry.path)
    in
    let more = List.length under - List.length shown in
    diagnostic ~suggestions:
      [
        (if more > 0 then
           Printf.sprintf
             "%d more under '%s'. Use search({ namespace: \"%s\" }) to list them."
             more name name
         else "Use search to find available tools.");
      ]
      "UnknownTool"
      (if shown = [] then
         Printf.sprintf "Tool '%s' is not callable." name
       else
         Printf.sprintf
           "Tool '%s' is not callable, it is a namespace. Did you mean %s?"
           name (disjunction shown))
  else
    let ns =
      match segments with
      | first :: _ :: _
        when List.exists (fun e -> starts_with e.path (first ^ ".")) entries ->
          Some first
      | _ -> None
    in
    let pool =
      match ns with
      | Some ns ->
          List.filter
            (fun e -> starts_with e.entry.path (ns ^ "."))
            index
      | None -> index
    in
    let query =
      match (ns, segments) with
      | Some _, _ :: rest -> String.concat " " rest
      | _ -> name
    in
    match rank index pool query with
    | closest :: _ ->
        diagnostic ~suggestions:[ "Use search to find available tools." ]
          "UnknownTool"
          (Printf.sprintf "Unknown tool '%s'. Did you mean %s?" name
             (Codemode.tool_expression closest.entry.path))
    | [] ->
        diagnostic ~suggestions:[ "Use search to find available tools." ]
          "UnknownTool"
          (Printf.sprintf "Unknown tool '%s'." name)

(* ---------- agents handler (core codemode/agents.ts) ----------

   The script-facing agent()/agent.start()/llm() semantics: option
   parsing with the original valid-options wording, schema output
   wrapping/checking, retries, and the usage-limit circuit breaker
   ("After any usage/rate limit, no more calls start"). The actual
   turns are injected ops: agent_turn runs one subagent child to
   completion, llm_turn one model call, start_worker opens a
   reusable worker. *)

type call_error = { message : string; limit : bool }

let call_error ?(limit = false) message = { message; limit }

type output_schema = { json : Message.json; wrapped : bool }

type agent_input = {
  prompt : string;
  agent : string option;
  model : string option;
  label : string option;
  output : output_schema option;
  retries : int;
}

type llm_input = {
  prompt : string;
  model : string option;
  system : string option;
  label : string option;
  output : output_schema option;
  retries : int;
}

type start_input = {
  agent : string option;
  model : string option;
  label : string option;
}

type ask_input = {
  message : string;
  output : output_schema option;
  retries : int;
}

type worker_ops = {
  ask : ask_input -> (Message.json, call_error) result;
  jobs : unit -> (Message.json, call_error) result;
  stop : unit -> (Message.json, call_error) result;
  close : unit -> unit;
}

type agents_ops = {
  agent_turn : agent_input -> (Message.json, call_error) result;
  llm_turn : llm_input -> (Message.json, call_error) result;
  start_worker : start_input -> (string * worker_ops, call_error) result;
}

let json_field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

(* output(): wrap a non-object root as { value }, moving root-only
   keywords and definitions up to the wrapper. *)
let compile_output schema =
  match schema with
  | Message.Object fields ->
      if json_field "type" schema = Some (Message.String "object") then
        Ok { json = schema; wrapped = false }
      else
        let root_only = [ "$schema"; "$id"; "$defs"; "definitions" ] in
        let lifted =
          List.filter (fun (key, _) -> List.mem key root_only) fields
        in
        let value =
          Message.Object
            (List.filter (fun (key, _) -> not (List.mem key root_only)) fields)
        in
        Ok
          {
            json =
              Message.Object
                (lifted
                @ [
                    ("type", Message.String "object");
                    ("properties", Message.Object [ ("value", value) ]);
                    ("required", Message.Array [ Message.String "value" ]);
                    ("additionalProperties", Message.Bool false);
                  ]);
            wrapped = true;
          }
  | _ -> Error "schema must be a JSON Schema object."

(* check(): validate an answer against the schema; the failure
   lists what to fix, at most 8 issues. Patterns are not enforced,
   matching the original. *)
let rec validate schema value path issues =
  let add message = issues := (path, message) :: !issues in
  (match json_field "const" schema with
  | Some expected when expected <> value ->
      add ("Expected " ^ Codemode.json_compact expected)
  | _ -> ());
  (match json_field "enum" schema with
  | Some (Message.Array values) when not (List.mem value values) ->
      add "Expected one of the enumerated values"
  | _ -> ());
  let alternatives name =
    match json_field name schema with
    | Some (Message.Array items) -> Some items
    | _ -> None
  in
  (match alternatives "anyOf" with
  | Some items
    when not
           (List.exists
              (fun item ->
                let sub = ref [] in
                validate item value path sub;
                !sub = [])
              items) ->
      add "Expected a value matching one of the alternatives"
  | _ -> ());
  (match alternatives "oneOf" with
  | Some items ->
      let matches =
        List.filter
          (fun item ->
            let sub = ref [] in
            validate item value path sub;
            !sub = [])
          items
      in
      if List.length matches <> 1 then
        add "Expected a value matching exactly one alternative"
  | _ -> ());
  (match alternatives "allOf" with
  | Some items ->
      List.iter (fun item -> validate item value path issues) items
  | None -> ());
  let type_matches type_ =
    match (type_, value) with
    | "string", Message.String _ -> true
    | "number", (Message.Int _ | Message.Float _) -> true
    | "integer", Message.Int _ -> true
    | "integer", Message.Float f -> f = Float.round f
    | "boolean", Message.Bool _ -> true
    | "null", Message.Null -> true
    | "array", Message.Array _ -> true
    | "object", Message.Object _ -> true
    | _ -> false
  in
  (match json_field "type" schema with
  | Some (Message.String type_) when not (type_matches type_) ->
      add ("Expected " ^ type_)
  | Some (Message.Array types)
    when not
           (List.exists
              (function
                | Message.String type_ -> type_matches type_ | _ -> false)
              types) ->
      add "Expected one of the listed types"
  | _ -> ());
  (match value with
  | Message.Object fields ->
      let properties =
        match json_field "properties" schema with
        | Some (Message.Object properties) -> properties
        | _ -> []
      in
      (match json_field "required" schema with
      | Some (Message.Array required) ->
          List.iter
            (function
              | Message.String name when not (List.mem_assoc name fields) ->
                  issues := (path, "Missing required property " ^ name) :: !issues
              | _ -> ())
            required
      | _ -> ());
      List.iter
        (fun (name, item) ->
          let child_path = if path = "" then name else path ^ "." ^ name in
          match List.assoc_opt name properties with
          | Some property -> validate property item child_path issues
          | None -> (
              match json_field "additionalProperties" schema with
              | Some (Message.Bool false) ->
                  issues :=
                    (child_path, "Unexpected property " ^ name) :: !issues
              | Some (Message.Object _ as additional) ->
                  validate additional item child_path issues
              | _ -> ()))
        fields
  | Message.Array items -> (
      match json_field "items" schema with
      | Some item_schema ->
          List.iteri
            (fun i item ->
              validate item_schema item
                (Printf.sprintf "%s[%d]" path i)
                issues)
            items
      | None -> ())
  | Message.String text ->
      let length = String.length text in
      (match json_field "minLength" schema with
      | Some (Message.Int min) when length < min ->
          add (Printf.sprintf "Expected at least %d characters" min)
      | _ -> ());
      (match json_field "maxLength" schema with
      | Some (Message.Int max) when length > max ->
          add (Printf.sprintf "Expected at most %d characters" max)
      | _ -> ())
  | Message.Int _ | Message.Float _ ->
      let number =
        match value with
        | Message.Int n -> float_of_int n
        | Message.Float f -> f
        | _ -> 0.
      in
      let bound name label compare =
        match json_field name schema with
        | Some (Message.Int bound) when compare number (float_of_int bound) ->
            add (label ^ " " ^ string_of_int bound)
        | Some (Message.Float bound) when compare number bound ->
            add (label ^ " " ^ Printf.sprintf "%g" bound)
        | _ -> ()
      in
      bound "minimum" "Expected a number greater than or equal to" ( < );
      bound "maximum" "Expected a number less than or equal to" ( > );
      bound "exclusiveMinimum" "Expected a number greater than" ( <= );
      bound "exclusiveMaximum" "Expected a number less than" ( >= )
  | _ -> ())

let check_output output value =
  let value =
    match value with
    | Message.String text -> (
        match Json.parse text with
        | Ok parsed ->
            let rec convert = function
              | Json.Null -> Message.Null
              | Json.Bool b -> Message.Bool b
              | Json.Number raw -> (
                  match int_of_string_opt raw with
                  | Some n -> Message.Int n
                  | None -> Message.Float (float_of_string raw))
              | Json.String s -> Message.String s
              | Json.Array items -> Message.Array (List.map convert items)
              | Json.Object fields ->
                  Message.Object
                    (List.map (fun (k, v) -> (k, convert v)) fields)
            in
            convert parsed
        | Error _ -> value)
    | other -> other
  in
  let issues = ref [] in
  validate output.json value "" issues;
  match List.rev !issues with
  | [] ->
      Ok
        (if output.wrapped then
           Option.value (json_field "value" value) ~default:Message.Null
         else value)
  | issues ->
      let shown = List.filteri (fun i _ -> i < 8) issues in
      let lines =
        List.map
          (fun (path, message) ->
            "- " ^ (if path = "" then "root" else path) ^ ": " ^ message)
          shown
        @
        if List.length issues > 8 then
          [ Printf.sprintf "- ...and %d more" (List.length issues - 8) ]
        else []
      in
      Error (String.concat "\n" lines)

(* Option parsing: excess properties and wrong types fail with the
   original valid-options wording. *)
let parse_options name valid value =
  match value with
  | None | Some Message.Null -> Ok []
  | Some (Message.Object fields) ->
      let invalid detail =
        Error
          (Printf.sprintf "%s() options are invalid (valid options: %s): %s"
             name (String.concat ", " valid) detail)
      in
      let rec go = function
        | [] -> Ok fields
        | (key, item) :: rest ->
            if not (List.mem key valid) then
              invalid ("unexpected property " ^ key)
            else if key = "retries" then
              match item with
              | Message.Int n when n >= 0 && n <= 3 -> go rest
              | _ -> invalid "retries must be an integer between 0 and 3"
            else if key = "schema" then go rest
            else
              match item with
              | Message.String _ -> go rest
              | _ -> invalid (key ^ " must be a string")
      in
      go fields
  | Some _ ->
      Error
        (Printf.sprintf "%s() options are invalid (valid options: %s): %s" name
           (String.concat ", " valid) "options must be an object")

let option_string fields name =
  match List.assoc_opt name fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let option_retries fields =
  match List.assoc_opt "retries" fields with
  | Some (Message.Int n) -> n
  | _ -> 0

let option_output name fields =
  match List.assoc_opt "schema" fields with
  | None -> Ok None
  | Some schema -> (
      match compile_output schema with
      | Ok output -> Ok (Some output)
      | Error message -> Error (Printf.sprintf "%s(): %s" name message))

let parse_prompt name args valid =
  match args with
  | Message.String prompt :: rest when Codemode.trim prompt <> "" -> (
      let options = match rest with options :: _ -> Some options | [] -> None in
      match parse_options name valid options with
      | Ok fields -> Ok (prompt, fields)
      | Error message -> Error message)
  | _ ->
      Error
        (Printf.sprintf "%s(prompt, options?) needs a non-empty prompt string."
           name)

(* agent() argument parsing, shared by the plain handler and the
   durable phases (agents.ts parseAgent runs in start and wait). *)
let agent_input_of_args args =
  match
    parse_prompt "agent" args [ "agent"; "model"; "label"; "schema"; "retries" ]
  with
  | Error message -> Error message
  | Ok (prompt, fields) -> (
      match option_output "agent" fields with
      | Error message -> Error message
      | Ok output ->
          Ok
            {
              prompt;
              agent = option_string fields "agent";
              model = option_string fields "model";
              label = option_string fields "label";
              output;
              retries = option_retries fields;
            })

let agents_handler_of_ops ops =
  let stopped = ref None in
  let workers = Hashtbl.create 8 in
  let not_started kind =
    match !stopped with
    | Some message ->
        Some
          (Printf.sprintf
             "%s() was not started: an earlier call hit a limit (%s)." kind
             message)
    | None -> None
  in
  (* gateCall + runCall: retries for non-limit failures, a limit
     stops the run from starting more calls of either kind. *)
  let run kind retries call =
    match not_started kind with
    | Some message -> Error message
    | None ->
        let rec attempt remaining =
          match !stopped with
          | Some message ->
              Error
                (Printf.sprintf "an earlier call hit a limit (%s)" message)
          | None -> (
              match call () with
              | Ok value -> Ok value
              | Error error ->
                  if error.limit then (
                    if !stopped = None then stopped := Some error.message;
                    Error error.message)
                  else if remaining > 0 then attempt (remaining - 1)
                  else Error error.message)
        in
        attempt retries
  in
  let with_output output result =
    match (output, result) with
    | Some output, Ok value -> check_output output value
    | _, other -> other
  in
  {
    agent =
      (fun args ->
        match
          parse_prompt "agent" args
            [ "agent"; "model"; "label"; "schema"; "retries" ]
        with
        | Error message -> Error message
        | Ok (prompt, fields) -> (
            match option_output "agent" fields with
            | Error message -> Error message
            | Ok output ->
                let input =
                  {
                    prompt;
                    agent = option_string fields "agent";
                    model = option_string fields "model";
                    label = option_string fields "label";
                    output;
                    retries = option_retries fields;
                  }
                in
                with_output output
                  (run "agent" input.retries (fun () -> ops.agent_turn input))));
    llm =
      (fun args ->
        match
          parse_prompt "llm" args
            [ "model"; "system"; "label"; "schema"; "retries" ]
        with
        | Error message -> Error message
        | Ok (prompt, fields) -> (
            match option_output "llm" fields with
            | Error message -> Error message
            | Ok output ->
                let input =
                  {
                    prompt;
                    model = option_string fields "model";
                    system = option_string fields "system";
                    label = option_string fields "label";
                    output;
                    retries = option_retries fields;
                  }
                in
                with_output output
                  (run "llm" input.retries (fun () -> ops.llm_turn input))));
    agent_start =
      (fun args ->
        let options = match args with options :: _ -> Some options | [] -> None in
        match parse_options "agent.start" [ "agent"; "model"; "label" ] options with
        | Error message -> Error message
        | Ok fields -> (
            match not_started "agent" with
            | Some message -> Error message
            | None -> (
                let input =
                  {
                    agent = option_string fields "agent";
                    model = option_string fields "model";
                    label = option_string fields "label";
                  }
                in
                match ops.start_worker input with
                | Error error ->
                    if error.limit && !stopped = None then
                      stopped := Some error.message;
                    Error error.message
                | Ok (id, worker) ->
                    Hashtbl.replace workers id (worker, ref false);
                    Ok (Message.Object [ ("id", Message.String id) ]))));
    worker =
      (fun op args ->
        let id =
          match args with
          | Message.String id :: _ -> id
          | _ -> ""
        in
        match Hashtbl.find_opt workers id with
        | None -> Error (Printf.sprintf "Worker %s is closed." id)
        | Some (worker, closed) -> (
            match op with
            | "ask" ->
                if !closed then
                  Error (Printf.sprintf "Worker %s is closed." id)
                else
                  let rest = match args with _ :: rest -> rest | [] -> [] in
                  (match
                     parse_prompt "handle.ask" rest [ "schema"; "retries" ]
                   with
                  | Error message -> Error message
                  | Ok (message, fields) -> (
                      match option_output "handle.ask" fields with
                      | Error message -> Error message
                      | Ok output ->
                          let input =
                            {
                              message;
                              output;
                              retries = option_retries fields;
                            }
                          in
                          with_output output
                            (run "agent" input.retries (fun () ->
                                 worker.ask input))))
            | "jobs" -> (
                match worker.jobs () with
                | Ok value -> Ok value
                | Error error -> Error error.message)
            | "stop" -> (
                match worker.stop () with
                | Ok value -> Ok value
                | Error error -> Error error.message)
            | "close" ->
                if not !closed then (
                  closed := true;
                  worker.close ());
                Ok Message.Null
            | _ -> Error ("unknown worker operation " ^ op)));
  }

(* ---------- JSON conversion ---------- *)

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some i -> Message.Int i
      | None -> Message.Float (float_of_string raw))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

(* ---------- JS host script ---------- *)

let host_script =
  {host|const vm = require("node:vm");
const fs = require("node:fs");
const crypto = require("node:crypto");
/* REPL blob store (repl.ts makeStore): cold bindings unload to
   SHA-256-addressed blobs and fault back in on first read. */
const blobStore = new Map();
const sha256 = (text) => crypto.createHash("sha256").update(text, "utf8").digest("hex");
const pathMod = require("node:path");
let nextReverse = 1;
const pending = new Map();
let buffer = "";
function send(obj) { process.stdout.write(JSON.stringify(obj) + "\n"); }
function reverse(method, params) {
  return new Promise((resolve, reject) => {
    const id = nextReverse++;
    pending.set(id, { resolve, reject });
    send({ reverseId: id, method, params });
  });
}
const sessions = new Map();

/* Local host work that never crosses to the OCaml side as a journaled
   call: Bun file/glob and path (full mode only). Fetch is journaled
   through fetch_begin/fetch_end so suspend can classify it. */
async function localCall(method, params) {
  if (method === "bun_file_text" || method === "bun_file_bytes") {
    const buf = fs.readFileSync(params.path);
    const sliced = params.range ? buf.subarray(params.range.offset, params.range.offset + params.range.length) : buf;
    return method === "bun_file_text" ? sliced.toString("utf8").replace(/^\uFEFF/, "") : sliced.toString("base64");
  }
  if (method === "bun_file_json") return JSON.parse(fs.readFileSync(params.path, "utf8").replace(/^\uFEFF/, ""));
  if (method === "bun_file_exists") { try { return fs.statSync(params.path).isFile(); } catch (e) { return false; } }
  if (method === "bun_file_stat") {
    try { const st = fs.statSync(params.path); return { size: st.size, mtimeMs: st.mtimeMs, type: st.isDirectory() ? "directory" : st.isFile() ? "file" : "other" }; }
    catch (e) { if (params.missingOk) return null; throw e; }
  }
  if (method === "bun_file_delete") { const st = fs.statSync(params.path); if (st.isDirectory()) { const e = new Error("EISDIR: illegal operation on a directory, unlink '" + params.path + "'"); e.code = "EISDIR"; throw e; } fs.unlinkSync(params.path); return null; }
  if (method === "bun_write") {
    if (params.createPath !== false) fs.mkdirSync(pathMod.dirname(params.path) || ".", { recursive: true });
    const data = params.dataBase64 ? Buffer.from(params.data, "base64") : params.data;
    if (params.append) fs.appendFileSync(params.path, data); else fs.writeFileSync(params.path, data);
    return Buffer.byteLength(data);
  }
  if (method === "bun_glob") {
    const root = params.cwd || ".";
    const out = [];
    const walk = (dir, prefix) => {
      let entries;
      try { entries = fs.readdirSync(dir, { withFileTypes: true }); } catch (e) { if (!prefix) throw e; return; }
      for (const e of entries) {
        const rel = prefix ? prefix + "/" + e.name : e.name;
        const type = e.isSymbolicLink() ? "symlink" : e.isDirectory() ? "directory" : "file";
        out.push({ path: rel, type });
        if (type === "directory" && (params.dot || !e.name.startsWith("."))) walk(pathMod.join(dir, e.name), rel);
      }
    };
    walk(root, "");
    return out;
  }
  if (method === "path") {
    const mod = params.flavor === "posix" ? pathMod.posix : params.flavor === "win32" ? pathMod.win32 : pathMod;
    const fn = mod[params.op];
    if (typeof fn !== "function") throw new Error("path." + params.op + " is not a function");
    return fn(...params.args);
  }
  if (method === "fetch_http") {
    /* fetch.ts: redirects followed here so each hop meets the same
       deny rules (fetch_check reverse call); manual returns the
       redirect response; 30s timeout. */
    let target = String(params.url).split("#")[0];
    let request = { method: params.method || "GET", headers: params.headers || undefined };
    if (params.body !== undefined && params.body !== null) request.body = params.bodyBase64 ? Buffer.from(params.body, "base64") : params.body;
    const redirectMode = params.redirect || "follow";
    const signal = typeof AbortSignal !== "undefined" && AbortSignal.timeout ? AbortSignal.timeout(30000) : undefined;
    for (let redirects = 0; ; redirects++) {
      const response = await fetch(target, { ...request, redirect: "manual", signal });
      const location = response.headers.get("location");
      if (![301, 302, 303, 307, 308].includes(response.status) || location === null || redirectMode === "manual") {
        const bytes = Buffer.from(await response.arrayBuffer());
        const headers = [];
        response.headers.forEach((value, key) => headers.push([key, value]));
        return { status: response.status, statusText: response.statusText, url: target, redirected: redirects > 0, headers, bodyBase64: bytes.toString("base64") };
      }
      try { if (response.body) await response.body.cancel(); } catch (e) {}
      if (redirectMode === "error") throw new TypeError("fetch got a redirect from " + target + " with redirect: \"error\".");
      if (redirects >= 20) throw new Error("Too many redirects (more than 20)");
      const next = new URL(location, target);
      if (next.protocol !== "http:" && next.protocol !== "https:") throw new Error("fetch cannot follow a redirect to " + next.protocol + " URLs.");
      if (next.username || next.password) throw new Error("fetch cannot follow a redirect with credentials in the URL.");
      next.hash = "";
      const checked = await reverse("fetch_check", { url: next.href, redirectedFrom: params.url });
      const methodNow = String(request.method || "GET").toUpperCase();
      const toGet = response.status === 303 ? methodNow !== "HEAD" : (response.status === 301 || response.status === 302) && methodNow === "POST";
      const headers = new Headers(request.headers);
      if (toGet) for (const name of ["content-type", "content-length", "content-encoding", "content-language", "content-location"]) headers.delete(name);
      if (new URL(target).origin !== next.origin) for (const name of ["authorization", "cookie", "proxy-authorization"]) headers.delete(name);
      request = { method: toGet ? "GET" : request.method, headers: [...headers.entries()], body: toGet ? undefined : request.body };
      target = checked && checked.url ? checked.url : next.href;
    }
  }
  throw new Error("unknown local method " + method);
}

/* The guest bootstrap runs inside the vm context, so every function,
   promise, error and object the program can reach is context-realm:
   tools.read.constructor is the context Function, whose global has no
   process/require. The host bridge exists only in this closure and
   only JSON strings cross it. */
const bootstrapSource = `(function (bridge, optsJson) {
  const opts = JSON.parse(optsJson);
  const logs = [];
  function call(method, params) {
    return new Promise((resolve, reject) => {
      bridge(method, JSON.stringify(params === undefined ? null : params), (errJson, resJson) => {
        if (errJson) {
          const e = JSON.parse(errJson);
          const err = new Error(e.message);
          err.__kind = e.kind;
          err.__suggestions = e.suggestions || [];
          reject(err);
        } else resolve(resJson === undefined ? undefined : JSON.parse(resJson));
      });
    });
  }
  let seed = (opts.seed >>> 0) || 1;
  Math.random = function () {
    seed = (seed + 0x6D2B79F5) >>> 0;
    let t = seed;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
  function fmt(x) {
    if (typeof x === "string") return x;
    if (typeof x === "number" || typeof x === "boolean" || typeof x === "bigint") return String(x);
    if (x === undefined) return "undefined";
    if (x === null) return "null";
    if (typeof x === "function") return "[Function" + (x.name ? ": " + x.name : "") + "]";
    if (typeof x === "symbol") return String(x);
    try {
      const text = JSON.stringify(x, (k, v) => typeof v === "number" && !Number.isFinite(v) ? String(v) : typeof v === "bigint" ? String(v) + "n" : v);
      return text === undefined ? String(x) : text;
    } catch (e) { return "[Circular]"; }
  }
  const writeLog = (...a) => logs.push(a.map(fmt).join(" "));
  globalThis.console = { log: writeLog, info: writeLog, warn: writeLog, error: writeLog, debug: writeLog,
    dir: (x) => logs.push(fmt(x)), table: (x) => logs.push(fmt(x)), trace: writeLog,
    assert: (cond, ...a) => { if (!cond) logs.push("Assertion failed" + (a.length ? ": " + a.map(fmt).join(" ") : "")); },
    count: () => {}, time: () => {}, timeEnd: () => {}, group: () => {}, groupEnd: () => {} };
  function toolProxy(path) {
    const fn = function (input) { return call("tool", { path: path.join("."), input: input === undefined ? {} : input }); };
    return new Proxy(fn, {
      get(_t, prop) {
        if (typeof prop !== "string") return undefined;
        if (prop === "then") return undefined;
        if (["constructor", "prototype", "name", "length", "call", "apply", "bind", "toString", "valueOf", "hasOwnProperty"].includes(prop)) return fn[prop];
        return toolProxy([...path, prop]);
      },
      apply(_t, _this, args) { return fn(args[0]); },
    });
  }
  globalThis.tools = toolProxy([]);
  globalThis.search = (q) => call("search", { input: q === undefined ? {} : q });
  globalThis.sessionID = opts.sessionID;
  globalThis.inputs = opts.inputs || {};
  function b64decode(text) {
    const chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    const clean = String(text).replace(/[^A-Za-z0-9+/=]/g, "");
    const bytes = [];
    let acc = 0, bits = 0;
    for (const c of clean) {
      if (c === "=") break;
      acc = (acc << 6) | chars.indexOf(c); bits += 6;
      if (bits >= 8) { bits -= 8; bytes.push((acc >> bits) & 255); }
    }
    return new Uint8Array(bytes);
  }
  function b64encode(bytes) {
    const chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
    let out = "";
    for (let i = 0; i < bytes.length; i += 3) {
      const a = bytes[i], b = i + 1 < bytes.length ? bytes[i + 1] : 0, c = i + 2 < bytes.length ? bytes[i + 2] : 0;
      out += chars[a >> 2] + chars[((a & 3) << 4) | (b >> 4)] + (i + 1 < bytes.length ? chars[((b & 15) << 2) | (c >> 6)] : "=") + (i + 2 < bytes.length ? chars[c & 63] : "=");
    }
    return out;
  }
  globalThis.atob = (text) => { const bytes = b64decode(text); let out = ""; for (const b of bytes) out += String.fromCharCode(b); return out; };
  globalThis.btoa = (text) => { const bytes = new Uint8Array(text.length); for (let i = 0; i < text.length; i++) bytes[i] = text.charCodeAt(i) & 255; return b64encode(bytes); };
  globalThis.TextEncoder = class { encode(text) { const s = unescape(encodeURIComponent(String(text))); const bytes = new Uint8Array(s.length); for (let i = 0; i < s.length; i++) bytes[i] = s.charCodeAt(i); return bytes; } };
  globalThis.TextDecoder = class { decode(bytes) { const view = bytes instanceof Uint8Array ? bytes : new Uint8Array(bytes); let s = ""; for (const b of view) s += String.fromCharCode(b); try { return decodeURIComponent(escape(s)); } catch (e) { return s; } } };
  globalThis.structuredClone = (value) => value === undefined ? undefined : JSON.parse(JSON.stringify(value));
  globalThis.crypto = {
    randomUUID: () => { const h = () => Math.floor(Math.random() * 65536).toString(16).padStart(4, "0"); return h() + h() + "-" + h() + "-4" + h().slice(1) + "-" + (8 + Math.floor(Math.random() * 4)).toString(16) + h().slice(1) + "-" + h() + h() + h(); },
    getRandomValues: (array) => { for (let i = 0; i < array.length; i++) array[i] = Math.floor(Math.random() * 256); return array; },
  };
  class URLSearchParams {
    constructor(init) {
      this._pairs = [];
      if (typeof init === "string") {
        for (const part of init.replace(/^\\?/, "").split("&")) {
          if (!part) continue;
          const eq = part.indexOf("=");
          const dec = (s) => { try { return decodeURIComponent(s.replace(/\\+/g, " ")); } catch (e) { return s; } };
          this._pairs.push(eq < 0 ? [dec(part), ""] : [dec(part.slice(0, eq)), dec(part.slice(eq + 1))]);
        }
      } else if (Array.isArray(init)) for (const pair of init) this._pairs.push([String(pair[0]), String(pair[1])]);
      else if (init && typeof init === "object") for (const k of Object.keys(init)) this._pairs.push([k, String(init[k])]);
    }
    get(name) { const found = this._pairs.find((p) => p[0] === name); return found ? found[1] : null; }
    getAll(name) { return this._pairs.filter((p) => p[0] === name).map((p) => p[1]); }
    has(name) { return this._pairs.some((p) => p[0] === name); }
    set(name, value) { this.delete(name); this._pairs.push([String(name), String(value)]); }
    append(name, value) { this._pairs.push([String(name), String(value)]); }
    delete(name) { this._pairs = this._pairs.filter((p) => p[0] !== name); }
    toString() { const enc = (s) => encodeURIComponent(s).replace(/%20/g, "+"); return this._pairs.map((p) => enc(p[0]) + "=" + enc(p[1])).join("&"); }
    get size() { return this._pairs.length; }
    sort() { this._pairs.sort((a, b) => a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0); }
    entries() { return this._pairs[Symbol.iterator](); }
    keys() { return this._pairs.map((p) => p[0])[Symbol.iterator](); }
    values() { return this._pairs.map((p) => p[1])[Symbol.iterator](); }
    forEach(fn) { for (const p of this._pairs) fn(p[1], p[0], this); }
    [Symbol.iterator]() { return this.entries(); }
  }
  /* WHATWG URL host parsing for special schemes: percent-decode,
     IDNA (UTS46 non-transitional subset: lowercase + punycode
     xn-- per label), forbidden host code points rejected. */
  const punycodeEncode = (input) => {
    const points = [...input].map((c) => c.codePointAt(0));
    let out = points.filter((cp) => cp < 128).map((cp) => String.fromCharCode(cp)).join("");
    const basic = out.length;
    if (basic > 0 && basic < points.length) out += "-";
    let n = 128, delta = 0, bias = 72, handled = basic;
    const adapt = (d, numPoints, first) => { d = first ? Math.floor(d / 700) : Math.floor(d / 2); d += Math.floor(d / numPoints); let k = 0; while (d > 455) { d = Math.floor(d / 35); k += 36; } return k + Math.floor(36 * d / (d + 38)); };
    const digit = (d) => String.fromCharCode(d < 26 ? 97 + d : 48 + d - 26);
    while (handled < points.length) {
      let m = Infinity;
      for (const cp of points) if (cp >= n && cp < m) m = cp;
      delta += (m - n) * (handled + 1); n = m;
      for (const cp of points) {
        if (cp < n) delta++;
        else if (cp === n) {
          let q = delta;
          for (let k = 36; ; k += 36) {
            const t = k <= bias ? 1 : k >= bias + 26 ? 26 : k - bias;
            if (q < t) break;
            out += digit(t + ((q - t) % (36 - t))); q = Math.floor((q - t) / (36 - t));
          }
          out += digit(q); bias = adapt(delta, handled + 1, handled === basic); delta = 0; handled++;
        }
      }
      delta++; n++;
    }
    return out;
  };
  /* WHATWG IPv4 parser: 1-4 dot parts, each decimal/octal(0)/hex(0x);
     last part spans the remaining bytes. Returns dotted quad, null
     when not an IPv4 form, throws on overflow like the spec. */
  const ipv4Number = (part) => {
    if (part === "") return null;
    let radix = 10, digits = part;
    if (/^0[xX]/.test(part)) { radix = 16; digits = part.slice(2); }
    else if (part.length > 1 && part[0] === "0") { radix = 8; digits = part.slice(1); }
    if (digits === "") return 0;
    const valid = radix === 16 ? /^[0-9a-fA-F]+$/ : radix === 8 ? /^[0-7]+$/ : /^[0-9]+$/;
    if (!valid.test(digits)) return null;
    return parseInt(digits, radix);
  };
  const ipv4Host = (host) => {
    const parts = host.split(".");
    if (parts.length > 1 && parts[parts.length - 1] === "") parts.pop();
    if (parts.length > 4) return null;
    const last = parts[parts.length - 1];
    if (!(/^[0-9]+$/.test(last) || ipv4Number(last) !== null)) return null;
    const numbers = [];
    for (const part of parts) {
      const n = ipv4Number(part);
      if (n === null) return null;
      numbers.push(n);
    }
    for (let i = 0; i < numbers.length - 1; i++) if (numbers[i] > 255) throw new TypeError("Invalid URL");
    const tail = numbers[numbers.length - 1];
    if (tail >= Math.pow(256, 5 - numbers.length)) throw new TypeError("Invalid URL");
    let value = tail;
    for (let i = 0; i < numbers.length - 1; i++) value += numbers[i] * Math.pow(256, 3 - i);
    return [24, 16, 8, 0].map((shift) => Math.floor(value / Math.pow(2, shift)) % 256).join(".");
  };
  const idnaHost = (hostname) => {
    let host = hostname;
    try { host = decodeURIComponent(host); } catch (e) { throw new TypeError("Invalid URL"); }
    host = host.replace(/[。．｡]/g, ".").toLowerCase();
    if (/[\0-\x20#%\/:<>?@\[\\\]^|]/.test(host)) throw new TypeError("Invalid URL");
    if (host.startsWith("[")) return host;
    const ipv4 = ipv4Host(host);
    if (ipv4 !== null) return ipv4;
    return host.split(".").map((label) => {
      if (label === "") return label;
      if (/^xn--/i.test(label)) return label.toLowerCase();
      return /^[\x00-\x7f]*$/.test(label) ? label : "xn--" + punycodeEncode(label);
    }).join(".");
  };
  class URL {
    constructor(url, base) {
      let text = String(url).trim();
      if (base !== undefined) {
        const b = new URL(base);
        if (!/^[A-Za-z][A-Za-z0-9+.-]*:/.test(text)) {
          if (text.startsWith("//")) text = b.protocol + text;
          else if (text.startsWith("/")) text = b.origin + text;
          else if (text.startsWith("?")) text = b.origin + b.pathname + text;
          else if (text.startsWith("#")) text = b.origin + b.pathname + b.search + text;
          else if (text === "") text = b.href;
          else text = b.origin + b.pathname.replace(/[^/]*$/, "") + text;
        }
      }
      const m = /^([A-Za-z][A-Za-z0-9+.-]*:)(?:\\/\\/([^/?#]*))?([^?#]*)(\\?[^#]*)?(#.*)?$/.exec(text);
      if (!m) throw new TypeError("Invalid URL: " + text);
      this._protocol = m[1].toLowerCase();
      const special = ["http:", "https:", "ws:", "wss:", "ftp:", "file:"].includes(this._protocol);
      if (special && m[2] === undefined && this._protocol !== "file:") throw new TypeError("Invalid URL: " + text);
      const authority = m[2] || "";
      const at = authority.lastIndexOf("@");
      const userinfo = at >= 0 ? authority.slice(0, at) : "";
      this._username = userinfo.split(":")[0] || "";
      this._password = userinfo.includes(":") ? userinfo.split(":").slice(1).join(":") : "";
      const hostPort = at >= 0 ? authority.slice(at + 1) : authority;
      let hostname = hostPort, port = "";
      if (hostPort.startsWith("[")) { const close = hostPort.indexOf("]"); hostname = hostPort.slice(0, close + 1); if (hostPort[close + 1] === ":") port = hostPort.slice(close + 2); }
      else { const colon = hostPort.lastIndexOf(":"); if (colon > 0 && /^\\d*$/.test(hostPort.slice(colon + 1))) { hostname = hostPort.slice(0, colon); port = hostPort.slice(colon + 1); } }
      if (special && this._protocol !== "file:" && hostname === "") throw new TypeError("Invalid URL: " + text);
      const defaults = { "http:": "80", "https:": "443", "ws:": "80", "wss:": "443", "ftp:": "21" };
      if (port !== "" && Number(port) > 65535) throw new TypeError("Invalid URL: " + text);
      this._hostname = special ? idnaHost(hostname) : hostname;
      this._port = port === defaults[this._protocol] ? "" : port.replace(/^0+(?=\\d)/, "");
      this._hasAuthority = m[2] !== undefined;
      let pathname = m[3] || (m[2] !== undefined ? "/" : "");
      if (special) {
        const segs = [];
        for (const seg of pathname.split("/")) { if (seg === ".") continue; else if (seg === "..") segs.pop(); else segs.push(seg); }
        pathname = segs.join("/");
        if (m[2] !== undefined && !pathname.startsWith("/")) pathname = "/" + pathname;
        if (pathname === "" && m[2] !== undefined) pathname = "/";
      }
      this._pathname = pathname;
      this._search = m[4] && m[4] !== "?" ? m[4] : "";
      this._hash = m[5] && m[5] !== "#" ? m[5] : "";
      const self = this;
      this.searchParams = new URLSearchParams(this._search);
      const sync = () => { const q = self.searchParams.toString(); self._search = q ? "?" + q : ""; };
      for (const op of ["set", "append", "delete"]) { const orig = this.searchParams[op].bind(this.searchParams); this.searchParams[op] = (...a) => { const r = orig(...a); sync(); return r; }; }
    }
    get protocol() { return this._protocol; } set protocol(v) { const t = String(v).replace(/:$/, "").toLowerCase(); if (/^[A-Za-z][A-Za-z0-9+.-]*$/.test(t)) this._protocol = t + ":"; }
    get username() { return this._username; } set username(v) { this._username = String(v); }
    get password() { return this._password; } set password(v) { this._password = String(v); }
    get hostname() { return this._hostname; } set hostname(v) { try { this._hostname = idnaHost(String(v)); } catch (e) {} }
    get port() { return this._port; } set port(v) { const t = String(v); if (/^\\d*$/.test(t) && Number(t || 0) <= 65535) this._port = t; }
    get host() { return this._port ? this._hostname + ":" + this._port : this._hostname; }
    set host(v) { const u = new URL(this._protocol + "//" + v); this._hostname = u._hostname; this._port = u._port; }
    get pathname() { return this._pathname; } set pathname(v) { const t = String(v); this._pathname = this._hasAuthority && t && !t.startsWith("/") ? "/" + t : t; }
    get search() { return this._search; } set search(v) { const t = String(v); this._search = t === "" || t === "?" ? "" : t.startsWith("?") ? t : "?" + t; this.searchParams = new URLSearchParams(this._search); }
    get hash() { return this._hash; } set hash(v) { const t = String(v); this._hash = t === "" || t === "#" ? "" : t.startsWith("#") ? t : "#" + t; }
    get origin() { return ["http:", "https:", "ws:", "wss:", "ftp:"].includes(this._protocol) ? this._protocol + "//" + this.host : "null"; }
    get href() {
      const auth = this._username ? this._username + (this._password ? ":" + this._password : "") + "@" : "";
      return this._protocol + (this._hasAuthority ? "//" + auth + this.host : "") + this._pathname + this._search + this._hash;
    }
    set href(v) { const u = new URL(v); Object.assign(this, u); }
    toString() { return this.href; }
    toJSON() { return this.href; }
    static parse(url, base) { try { return new URL(url, base); } catch (e) { return null; } }
    static canParse(url, base) { try { new URL(url, base); return true; } catch (e) { return false; } }
  }
  globalThis.URL = URL;
  globalThis.URLSearchParams = URLSearchParams;
  class Headers {
    constructor(init) {
      this._map = new Map();
      if (Array.isArray(init)) for (const pair of init) this.set(pair[0], pair[1]);
      else if (init && typeof init === "object") for (const k of Object.keys(init)) this.set(k, init[k]);
    }
    get(name) { const v = this._map.get(String(name).toLowerCase()); return v === undefined ? null : v; }
    has(name) { return this._map.has(String(name).toLowerCase()); }
    set(name, value) { this._map.set(String(name).toLowerCase(), String(value)); }
    append(name, value) { const k = String(name).toLowerCase(); this._map.set(k, this._map.has(k) ? this._map.get(k) + ", " + value : String(value)); }
    delete(name) { this._map.delete(String(name).toLowerCase()); }
    entries() { return this._map.entries(); }
    keys() { return this._map.keys(); }
    values() { return this._map.values(); }
    forEach(fn) { this._map.forEach((v, k) => fn(v, k, this)); }
    [Symbol.iterator]() { return this.entries(); }
  }
  globalThis.Headers = Headers;
  class Response {
    constructor(data) {
      this.status = data.status;
      this.statusText = data.statusText || "";
      this.ok = data.status >= 200 && data.status < 300;
      this.url = data.url || "";
      this.redirected = !!data.redirected;
      this.headers = new Headers(data.headers || []);
      this._bytes = data.bodyBase64 ? b64decode(data.bodyBase64) : new TextEncoder().encode(data.body || "");
      this.bodyUsed = false;
      const self = this;
      this.body = {
        getReader: () => { let done = false; return { read: async () => { if (done) return { done: true, value: undefined }; done = true; self.bodyUsed = true; return { done: false, value: self._bytes }; }, cancel: async () => { done = true; }, releaseLock: () => {} }; },
        [Symbol.asyncIterator]: async function* () { self.bodyUsed = true; yield self._bytes; },
      };
    }
    async text() { this.bodyUsed = true; return new TextDecoder().decode(this._bytes); }
    async json() { return JSON.parse(await this.text()); }
    async arrayBuffer() { this.bodyUsed = true; return this._bytes.buffer.slice(this._bytes.byteOffset, this._bytes.byteOffset + this._bytes.byteLength); }
    async bytes() { this.bodyUsed = true; return this._bytes; }
    async blob() { const type = this.headers.get("content-type") || ""; const bytes = this._bytes; return { type, size: bytes.length, text: async () => new TextDecoder().decode(bytes), arrayBuffer: async () => bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength) }; }
    clone() { const copy = new Response({ status: this.status, statusText: this.statusText, url: this.url, redirected: this.redirected, headers: [...this.headers.entries()], bodyBase64: b64encode(this._bytes) }); return copy; }
  }
  globalThis.Response = Response;
  globalThis.fetch = async (url, init) => {
    const text = String(url && url.href ? url.href : url);
    const given = init || {};
    if (given.method !== undefined && typeof given.method !== "string") throw new TypeError("fetch method must be a string");
    const method = typeof given.method === "string" ? given.method.toUpperCase() : "GET";
    let body = given.body;
    let bodyBase64 = false;
    if (body !== undefined && body !== null) {
      if (typeof body === "string") {}
      else if (body instanceof URLSearchParams) body = body.toString();
      else if (body instanceof Uint8Array) { body = b64encode(body); bodyBase64 = true; }
      else if (body instanceof ArrayBuffer) { body = b64encode(new Uint8Array(body)); bodyBase64 = true; }
      else if (body && typeof body.text === "function" && typeof body.name === "string") body = await body.text();
      else throw new TypeError("A fetch body must be a string, a Uint8Array, an ArrayBuffer, URLSearchParams, or a file from Bun.file().");
    }
    const headers = given.headers instanceof Headers ? [...given.headers.entries()] : given.headers;
    const begun = await call("fetch_begin", { url: text, method, body: body === undefined ? null : body, bodyBase64, headers: headers || null, redirect: given.redirect || null });
    if (begun && begun.replayed) return new Response(begun.replayed);
    if (begun && begun.api) return new Response(begun.api);
    try {
      const data = await call("fetch_http", { url: text, method, body: body === undefined ? null : body, bodyBase64, headers: headers || null, redirect: given.redirect || null });
      await call("fetch_end", { seq: begun.seq, result: data });
      return new Response(data);
    } catch (e) {
      await call("fetch_end", { seq: begun.seq, error: { kind: e.__kind || "ExecutionFailure", message: e.message } }).catch(() => {});
      throw e;
    }
  };
  if (opts.agents) {
    const agent = Object.assign(
      (prompt, options) => call("agent", { args: [prompt, options || {}] }),
      { start: (options) => call("agent_start", { args: [options || {}] }).then((h) => ({
          id: h && h.id,
          ask: (message, options2) => call("worker", { op: "ask", id: h && h.id, args: [message, options2 || {}] }),
          jobs: () => call("worker", { op: "jobs", id: h && h.id, args: [] }),
          stop: () => call("worker", { op: "stop", id: h && h.id, args: [] }),
          close: () => call("worker", { op: "close", id: h && h.id, args: [] }),
        })) });
    globalThis.agent = agent;
    globalThis.llm = (prompt, options) => call("llm", { args: [prompt, options || {}] });
  }
  if (opts.full) {
    const pathFlavor = (flavor) => {
      const flavored = {};
      for (const op of ["join", "resolve", "normalize", "dirname", "basename", "extname", "isAbsolute", "relative", "parse", "format", "toNamespacedPath"]) {
        flavored[op] = (...args) => {
          let result;
          bridge("path_sync", JSON.stringify({ flavor, op, args }), (errJson, resJson) => {
            if (errJson) throw new Error(JSON.parse(errJson).message);
            result = JSON.parse(resJson);
          });
          return result;
        };
      }
      flavored.sep = flavor === "win32" ? "\\\\" : "/";
      flavored.delimiter = flavor === "win32" ? ";" : ":";
      return flavored;
    };
    const pathGlobal = pathFlavor("default");
    pathGlobal.posix = pathFlavor("posix");
    pathGlobal.win32 = pathFlavor("win32");
    globalThis.path = pathGlobal;
    const globMatch = (pattern, name, dot) => {
      const esc = (c) => ".+^$()|".includes(c) || c === String.fromCharCode(92) ? String.fromCharCode(92) + c : c;
      const seg = (part) => {
        let out = "";
        for (let i = 0; i < part.length; i++) {
          const c = part[i];
          if (c === "*") out += "[^/]*";
          else if (c === "?") out += "[^/]";
          else if (c === "[") { let j = i + 1; if (part[j] === "!") j++; if (part[j] === "]") j++; while (j < part.length && part[j] !== "]") j++; if (j >= part.length) out += String.fromCharCode(92) + "["; else { let cls = part.slice(i + 1, j); if (cls.startsWith("!")) cls = "^" + cls.slice(1); out += "[" + cls.split(String.fromCharCode(92)).join(String.fromCharCode(92, 92)) + "]"; i = j; } }
          else if (c === "{") { let depth = 1, j = i + 1; while (j < part.length && depth > 0) { if (part[j] === "{") depth++; else if (part[j] === "}") depth--; j++; } if (depth > 0) out += String.fromCharCode(92) + "{"; else { const alts = part.slice(i + 1, j - 1).split(","); out += "(?:" + alts.map(seg).join("|") + ")"; i = j - 1; } }
          else out += esc(c);
        }
        return out;
      };
      const parts = String(pattern).replace(/^(\\.\\/)+/, "").split("/");
      let source = "^";
      parts.forEach((part, idx) => {
        const last = idx === parts.length - 1;
        if (part === "**") source += last ? "(?:[^/]+/)*[^/]*" : "(?:[^/]+/)*";
        else {
          const dotGuard = !dot && !part.startsWith(".") ? "(?!" + String.fromCharCode(92) + ".)" : "";
          source += dotGuard + seg(part) + (last ? "" : "/");
        }
      });
      source += "$";
      return new RegExp(source).test(name);
    };
    const supports = (api, options, supported) => {
      const bad = Object.keys(options || {}).find((k) => !supported.includes(k));
      if (bad !== undefined) throw new TypeError(api + " does not support the \\"" + bad + "\\" option in Code Mode. Supported options: " + supported.join(", ") + ".");
    };
    const mimeTypes = { txt: "text/plain;charset=utf-8", log: "text/plain;charset=utf-8", ini: "text/plain;charset=utf-8", js: "text/javascript;charset=utf-8", mjs: "text/javascript;charset=utf-8", cjs: "text/javascript;charset=utf-8", jsx: "text/javascript;charset=utf-8", ts: "text/javascript;charset=utf-8", mts: "text/javascript;charset=utf-8", cts: "text/javascript;charset=utf-8", tsx: "text/javascript;charset=utf-8", json: "application/json;charset=utf-8", map: "application/json;charset=utf-8", html: "text/html;charset=utf-8", htm: "text/html;charset=utf-8", css: "text/css;charset=utf-8", md: "text/markdown", csv: "text/csv", yaml: "text/yaml", yml: "text/yaml", toml: "application/toml", xml: "application/xml", pdf: "application/pdf", zip: "application/zip", gz: "application/gzip", tar: "application/x-tar", wasm: "application/wasm", svg: "image/svg+xml", png: "image/png", jpg: "image/jpeg", jpeg: "image/jpeg", gif: "image/gif", webp: "image/webp", avif: "image/avif", ico: "image/x-icon", mp3: "audio/mpeg", wav: "audio/x-wav", mp4: "video/mp4", webm: "video/webm", woff: "font/woff", woff2: "font/woff2", ttf: "font/ttf", otf: "font/otf" };
    const mimeOf = (name) => { const dot = name.lastIndexOf("."); return (dot >= 0 && mimeTypes[name.slice(dot + 1).toLowerCase()]) || "application/octet-stream"; };
    const syncCall = (method, params) => {
      let result, failure;
      bridge("bun_sync", JSON.stringify({ method, params }), (errJson, resJson) => { if (errJson) failure = JSON.parse(errJson); else result = JSON.parse(resJson); });
      if (failure) { const e = new Error(failure.message); e.__kind = failure.kind; throw e; }
      return result;
    };
    const bunFile = (name, type, size, lastModified, range) => {
      const readParams = range ? { path: name, range } : { path: name };
      const index = (value, fallback) => typeof value !== "number" ? fallback : value < 0 ? Math.max(size + value, 0) : Math.min(value, size);
      const unlink = () => call("bun_file_delete", { path: name });
      return {
        name, type, size, lastModified,
        text: () => call("bun_file_text", readParams),
        json: async () => JSON.parse(await call("bun_file_text", readParams)),
        bytes: async () => b64decode(await call("bun_file_bytes", readParams)),
        arrayBuffer: async () => { const bytes = b64decode(await call("bun_file_bytes", readParams)); return bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength); },
        exists: () => call("bun_file_exists", { path: name }),
        stat: async () => { const info = await call("bun_file_stat", { path: name }); return { size: info.size, mtimeMs: info.mtimeMs, mtime: new Date(info.mtimeMs), isFile: () => info.type === "file", isDirectory: () => info.type === "directory", isSymbolicLink: () => info.type === "symlink" }; },
        slice: (...args) => { const start = index(args[0], 0); const length = Math.max(index(args[1], size) - start, 0); return bunFile(name, args.find((a) => typeof a === "string") ?? type, length, lastModified, { offset: (range ? range.offset : 0) + start, length }); },
        write: (data) => bunWrite(name, data),
        delete: unlink, unlink,
        writer: (options) => {
          supports("A file writer", options, ["highWaterMark"]);
          const chunks = []; let buffered = 0, started = false;
          const flush = async () => { if (chunks.length === 0) return 0; const data = chunks.join(""); chunks.length = 0; buffered = 0; const n = await call("bun_write", { path: name, data, createPath: false, append: started }); started = true; return n; };
          return { write: (chunk) => { const text = typeof chunk === "string" ? chunk : chunk instanceof Uint8Array ? new TextDecoder().decode(chunk) : chunk instanceof ArrayBuffer ? new TextDecoder().decode(new Uint8Array(chunk)) : undefined; if (text === undefined) throw new TypeError("A file writer takes a string, a Uint8Array, or an ArrayBuffer."); chunks.push(text); buffered += text.length; return buffered < (options && options.highWaterMark !== undefined ? options.highWaterMark : Infinity) ? text.length : flush().then(() => text.length); }, flush, end: flush };
        },
      };
    };
    const bunWrite = async (dest, data, options) => {
      supports("Bun.write", options, ["createPath"]);
      const name = String(dest && dest.name ? dest.name : dest && dest.href ? dest.href.replace(/^file:\\/\\//, "") : dest);
      let text, dataBase64 = false;
      if (typeof data === "string") text = data;
      else if (typeof data === "number" || typeof data === "boolean") text = String(data);
      else if (data instanceof Uint8Array) { text = b64encode(data); dataBase64 = true; }
      else if (data instanceof ArrayBuffer) { text = b64encode(new Uint8Array(data)); dataBase64 = true; }
      else if (data && typeof data.text === "function") text = await data.text();
      else throw new TypeError("Bun.write expects a string, a Uint8Array, an ArrayBuffer, a BunFile, or a Response as the data to write.");
      return call("bun_write", { path: name, data: text, dataBase64, createPath: !options || options.createPath !== false });
    };
    const scanEntries = (pattern, input, entries) => {
      const options = typeof input === "string" ? { cwd: input } : input;
      supports("A Bun.Glob scan", options, ["cwd", "dot", "absolute", "onlyFiles"]);
      const cwd = (options && options.cwd) || ".";
      const absolutePattern = pattern.startsWith("/");
      return entries.filter((e) => (!options || options.onlyFiles !== false ? e.type === "file" : true))
        .filter((e) => globMatch(pattern, absolutePattern ? cwd.replace(/\\/$/, "") + "/" + e.path : e.path, !!(options && options.dot)))
        .map((e) => options && options.absolute ? cwd.replace(/\\/$/, "") + "/" + e.path : e.path);
    };
    globalThis.Bun = {
      file: (p, options) => {
        supports("Bun.file", options, ["type"]);
        const name = String(p && p.href ? p.href.replace(/^file:\\/\\//, "") : p);
        let info = null;
        try { info = syncCall("bun_file_stat", { path: name, missingOk: true }); } catch (e) { info = null; }
        return bunFile(name, (options && options.type) || mimeOf(name), info ? info.size : 0, info ? Math.trunc(info.mtimeMs) : 4503599627370495, null);
      },
      write: bunWrite,
      Glob: class {
        constructor(pattern) { if (typeof pattern !== "string") throw new TypeError("Bun.Glob expects a pattern string."); this.pattern = pattern; }
        match(name) { return globMatch(this.pattern, String(name), true); }
        async scan(input) { const options = typeof input === "string" ? { cwd: input } : input; supports("A Bun.Glob scan", options, ["cwd", "dot", "absolute", "onlyFiles"]); const entries = await call("bun_glob", { pattern: this.pattern, cwd: (options && options.cwd) || ".", dot: !!(options && options.dot) }); return scanEntries(this.pattern, input, entries); }
        scanSync(input) { const options = typeof input === "string" ? { cwd: input } : input; supports("A Bun.Glob scan", options, ["cwd", "dot", "absolute", "onlyFiles"]); const entries = syncCall("bun_glob", { pattern: this.pattern, cwd: (options && options.cwd) || ".", dot: !!(options && options.dot) }); return scanEntries(this.pattern, input, entries); }
      },
    };
  }
  const modules = {};
  modules.url = { URL, URLSearchParams, default: { URL, URLSearchParams } };
  modules.crypto = { randomUUID: globalThis.crypto.randomUUID, getRandomValues: globalThis.crypto.getRandomValues, webcrypto: globalThis.crypto };
  modules.util = { TextEncoder, TextDecoder, format: (...a) => a.map(fmt).join(" "), inspect: (x) => fmt(x) };
  modules.buffer = { Buffer: undefined };
  if (opts.full) { modules.path = globalThis.path; modules.bun = globalThis.Bun; }
  const moduleError = (name) => {
    if (name.startsWith(".") || name.startsWith("/")) return new Error("Cannot import " + JSON.stringify(name) + ": local files can't be imported.");
    const bare = name.replace(/^node:/, "");
    if (["fs", "fs/promises", "child_process", "os", "net", "http", "https", "stream", "events", "worker_threads", "path", "bun"].includes(bare))
      return new Error("Cannot import " + JSON.stringify(name) + ": this runtime doesn't provide it.");
    return new Error("Cannot import " + JSON.stringify(name) + ": packages can't be installed here.");
  };
  const loadModule = (name) => {
    const bare = String(name).replace(/^node:/, "");
    if (Object.prototype.hasOwnProperty.call(modules, bare)) return modules[bare];
    throw moduleError(String(name));
  };
  globalThis.require = (name) => loadModule(name);
  globalThis.__importModule = (name) => {
    try { const mod = loadModule(name); return Promise.resolve(mod && mod.default !== undefined && (mod === modules.url) ? { ...mod } : Object.assign({ default: mod }, mod)); }
    catch (e) { return Promise.reject(e); }
  };
  globalThis.__importNamed = (name, names) => {
    const mod = loadModule(name);
    for (const wanted of names) {
      if (!(wanted in mod) && !(mod.default && wanted in mod.default))
        throw new SyntaxError(JSON.stringify(name) + " has no export named " + JSON.stringify(wanted) + ".");
    }
    return mod;
  };
  for (const name of ["process", "module", "exports", "Buffer", "setTimeout", "setInterval", "setImmediate", "queueMicrotask", "Deno", "global", "__dirname", "__filename", "WebSocket", "XMLHttpRequest", "Worker", "navigator", "location", "document", "window", "alert", "prompt", "confirm"]) {
    if (!(name in globalThis) || name !== "Buffer") globalThis[name] = undefined;
  }
  if (!opts.full) globalThis.Bun = undefined;
  const skipBindings = new Set(["console", "tools", "search", "sessionID", "inputs", "fetch", "agent", "llm", "path", "Bun", "globalThis", "require", "__importModule", "__importNamed", "URL", "URLSearchParams", "Headers", "Response", "TextEncoder", "TextDecoder", "structuredClone", "crypto", "atob", "btoa", "process", "module", "exports", "Buffer", "setTimeout", "setInterval", "setImmediate", "queueMicrotask", "Deno", "global", "__dirname", "__filename", "WebSocket", "XMLHttpRequest", "Worker", "navigator", "location", "document", "window", "alert", "prompt", "confirm"]);
  /* LostNative: a host function has no data form, so a saved binding
     holding one restores as a placeholder whose call fails clearly. */
  const lostNative = (name) => {
    const fn = function () { throw new TypeError("The function " + name + " came from the host and was lost when the run was suspended; get it again after resuming."); };
    Object.defineProperty(fn, "name", { value: name });
    fn.__lostNative = name;
    return fn;
  };
  const syncBridge = (method, params) => {
    let result, failure;
    bridge(method, JSON.stringify(params), (errJson, resJson) => {
      if (errJson) failure = JSON.parse(errJson); else result = JSON.parse(resJson);
    });
    if (failure) { const e = new Error(failure.message); e.__kind = failure.kind; throw e; }
    return result;
  };
  const encodeValue = (value, name, seen) => {
    if (typeof value === "function") return { $lostNative: value.__lostNative || value.name || name };
    if (value === undefined) return { $undefined: true };
    if (value === null || typeof value !== "object") return value;
    if (seen.has(value)) return { $circular: true };
    seen.add(value);
    let out;
    if (value instanceof Date) out = { $date: value.toISOString() };
    else if (value instanceof Map) out = { $map: [...value.entries()].map((pair) => [encodeValue(pair[0], name, seen), encodeValue(pair[1], name, seen)]) };
    else if (value instanceof Set) out = { $set: [...value.values()].map((item) => encodeValue(item, name, seen)) };
    else if (value instanceof Uint8Array) out = { $bytes: b64encode(value) };
    else if (Array.isArray(value)) out = value.map((item) => encodeValue(item, name, seen));
    else {
      out = {};
      for (const key of Object.keys(value)) {
        try { out[key] = encodeValue(value[key], key, seen); } catch (e) {}
      }
    }
    seen.delete(value);
    return out;
  };
  const decodeValue = (value) => {
    if (value === null || typeof value !== "object") return value;
    if (Array.isArray(value)) return value.map(decodeValue);
    const keys = Object.keys(value);
    if (keys.length === 1 && keys[0] === "$lostNative") return lostNative(String(value.$lostNative));
    if (keys.length === 1 && keys[0] === "$undefined") return undefined;
    if (keys.length === 1 && keys[0] === "$date") return new Date(value.$date);
    if (keys.length === 1 && keys[0] === "$map") return new Map(value.$map.map((pair) => [decodeValue(pair[0]), decodeValue(pair[1])]));
    if (keys.length === 1 && keys[0] === "$set") return new Set(value.$set.map(decodeValue));
    if (keys.length === 1 && keys[0] === "$bytes") return b64decode(value.$bytes);
    if (keys.length === 1 && keys[0] === "$circular") return {};
    if (keys.length === 1 && keys[0] === "$blob") return decodeValue(JSON.parse(syncBridge("blob_get", { hash: value.$blob }).text));
    const out = {};
    for (const key of keys) out[key] = decodeValue(value[key]);
    return out;
  };
  let cellIndex = 0;
  let reloadCount = 0;
  const bindingMeta = new Map();
  const unloadedBindings = new Set();
  const bindingKeys = () => Object.keys(globalThis).filter((key) => !skipBindings.has(key));
  const installBlobBinding = (key, hash) => {
    unloadedBindings.add(key);
    Object.defineProperty(globalThis, key, {
      configurable: true, enumerable: true,
      get() {
        const text = syncBridge("blob_get", { hash }).text;
        const value = decodeValue(JSON.parse(text));
        unloadedBindings.delete(key);
        reloadCount++;
        bindingMeta.set(key, { cell: cellIndex, text });
        Object.defineProperty(globalThis, key, { configurable: true, enumerable: true, writable: true, value });
        return value;
      },
      set(value) {
        unloadedBindings.delete(key);
        Object.defineProperty(globalThis, key, { configurable: true, enumerable: true, writable: true, value });
      },
    });
  };
  return {
    resetLogs: () => { logs.length = 0; },
    logsJson: () => JSON.stringify(logs),
    setInputs: (json) => { globalThis.inputs = JSON.parse(json); },
    noteCell: () => {
      cellIndex++;
      for (const key of bindingKeys()) {
        if (unloadedBindings.has(key)) continue;
        let text;
        try { text = JSON.stringify(encodeValue(globalThis[key], key, new Set())); } catch (e) { continue; }
        const meta = bindingMeta.get(key);
        if (!meta || meta.text !== text) bindingMeta.set(key, { cell: cellIndex, text });
      }
    },
    snapshotJson: () => {
      const bindings = {};
      const info = [];
      for (const key of bindingKeys()) {
        if (unloadedBindings.has(key)) {
          const meta = bindingMeta.get(key);
          const hash = meta && meta.hash;
          bindings[key] = { $blob: hash };
          info.push({ name: key, kind: "blob", bytes: meta ? meta.bytes : 0 });
          continue;
        }
        const value = globalThis[key];
        const kind = typeof value === "function" ? "function" : Array.isArray(value) ? "array" : value === null ? "null" : typeof value;
        let size = 0;
        try {
          const encoded = encodeValue(value, key, new Set());
          const text = JSON.stringify(encoded);
          size = text === undefined ? 0 : text.length;
          if (text !== undefined) bindings[key] = encoded;
        } catch (e) {}
        info.push({ name: key, kind, bytes: size });
      }
      return JSON.stringify({ bindings, info });
    },
    restoreJson: (json, blobsJson) => {
      if (blobsJson) syncBridge("blob_load_all", { blobs: JSON.parse(blobsJson) });
      const bindings = JSON.parse(json);
      for (const key of Object.keys(bindings)) {
        const value = bindings[key];
        if (value && typeof value === "object" && !Array.isArray(value) && Object.keys(value).length === 1 && typeof value.$blob === "string") {
          bindingMeta.set(key, { cell: cellIndex, hash: value.$blob, bytes: 0 });
          installBlobBinding(key, value.$blob);
        } else {
          globalThis[key] = decodeValue(value);
        }
      }
    },
    /* session.trim: unload cold bindings (none changed since the
       previous cell) big enough to be worth a blob; all unloads
       every unloadable binding. Reloads fault back in on read. */
    trimJson: (all) => {
      const unloaded = [];
      const skipped = [];
      for (const key of bindingKeys()) {
        if (unloadedBindings.has(key)) continue;
        const value = globalThis[key];
        let text;
        try { text = JSON.stringify(encodeValue(value, key, new Set())); } catch (e) { text = undefined; }
        const bytes = text === undefined ? 0 : text.length;
        const meta = bindingMeta.get(key);
        const cold = !meta || meta.cell < cellIndex;
        if (typeof value === "function" || text === undefined) {
          if (all) skipped.push({ name: key, bytes });
          continue;
        }
        if (!all && (!cold || bytes < 8192)) continue;
        const hash = syncBridge("blob_put", { text }).hash;
        bindingMeta.set(key, { cell: meta ? meta.cell : 0, hash, bytes, text });
        installBlobBinding(key, hash);
        unloaded.push({ name: key, bytes });
      }
      const result = { unloaded, skipped, reloads: reloadCount };
      reloadCount = 0;
      return JSON.stringify(result);
    },
  };
})`;

function bridgeFor() {
  return (method, paramsJson, cb) => {
    const params = JSON.parse(paramsJson);
    const done = (result) => cb(null, JSON.stringify(result === undefined ? null : result));
    const fail = (e) => cb(JSON.stringify({ kind: e && e.__kind ? e.__kind : "ExecutionFailure", message: e && e.message ? String(e.message) : String(e), suggestions: e && e.__suggestions ? e.__suggestions : [] }), null);
    if (method === "blob_put") {
      const hash = sha256(params.text);
      if (!blobStore.has(hash)) blobStore.set(hash, params.text);
      done({ hash });
      return;
    }
    if (method === "blob_get") {
      const text = blobStore.get(params.hash);
      if (text === undefined) { fail(Object.assign(new Error("Missing REPL blob " + params.hash + ": a saved variable can't be loaded anymore. Store what you need under a new name instead of reading or redeclaring it."), { __kind: "SnapshotError" })); return; }
      if (sha256(text) !== params.hash) { fail(Object.assign(new Error("Unreadable REPL blob " + params.hash + ": a saved variable can't be loaded anymore. Store what you need under a new name instead of reading or redeclaring it."), { __kind: "SnapshotError" })); return; }
      done({ text });
      return;
    }
    if (method === "blob_load_all") {
      for (const hash of Object.keys(params.blobs || {})) blobStore.set(hash, Buffer.from(params.blobs[hash], "base64").toString("utf8"));
      done({ ok: true });
      return;
    }
    if (method === "bun_sync") {
      /* Synchronous host work (Bun.file stat at open, Glob scanSync):
         fs calls here are sync, so the guest callback fires before
         bridge() returns, as path_sync does. */
      try {
        const m = params.method, q = params.params;
        if (m === "bun_file_stat") {
          try { const st = fs.statSync(q.path); done({ size: st.size, mtimeMs: st.mtimeMs, type: st.isDirectory() ? "directory" : st.isFile() ? "file" : "other" }); }
          catch (e) { if (q.missingOk) done(null); else throw e; }
        } else if (m === "bun_glob") {
          const root = q.cwd || ".";
          const out = [];
          const walk = (dir, prefix) => {
            let entries;
            try { entries = fs.readdirSync(dir, { withFileTypes: true }); } catch (e) { if (!prefix) throw e; return; }
            for (const e of entries) {
              const rel = prefix ? prefix + "/" + e.name : e.name;
              const type = e.isSymbolicLink() ? "symlink" : e.isDirectory() ? "directory" : "file";
              out.push({ path: rel, type });
              if (type === "directory" && (q.dot || !e.name.startsWith("."))) walk(pathMod.join(dir, e.name), rel);
            }
          };
          walk(root, "");
          done(out);
        } else throw new Error("unknown sync method " + m);
      } catch (e) { fail(e); }
      return;
    }
    if (method === "path_sync") {
      try {
        const mod = params.flavor === "posix" ? pathMod.posix : params.flavor === "win32" ? pathMod.win32 : pathMod;
        done(mod[params.op](...params.args));
      } catch (e) { fail(e); }
      return;
    }
    if (["fetch_http"].includes(method)) {
      localCall(method, params).then(done, fail);
      return;
    }
    reverse(method, params).then(done, fail);
  };
}

function makeContext(opts) {
  const sandbox = {};
  const ctx = vm.createContext(sandbox);
  const api = vm.runInContext(bootstrapSource, ctx, { filename: "<bootstrap>" })(
    bridgeFor(),
    JSON.stringify({ sessionID: opts.sessionID, inputs: opts.inputs || {}, agents: !!opts.agents, full: !!opts.full, seed: opts.seed || 1 })
  );
  return { ctx, api };
}
function transform(code) {
  let src = code;
  if (typeof Bun !== "undefined" && Bun.Transpiler) {
    try { const out = new Bun.Transpiler({ loader: "ts" }).transformSync(src); const text = typeof out === "string" ? out : out && out.code; if (typeof text === "string") src = text; } catch (e) { /* compile reports */ }
  }
  /* Static imports load extension/builtin globals by module name. */
  src = src.replace(/^[ \t]*import\s+["']([^"']+)["'];?[ \t]*$/gm, "require(\"$1\");");
  src = src.replace(/^[ \t]*import\s+([A-Za-z_$][\w$]*)\s*,\s*\{([^}]*)\}\s+from\s+["']([^"']+)["'];?[ \t]*$/gm, (m, def, named, mod) => {
    const names = named.split(",").map((s) => s.trim()).filter(Boolean);
    const checks = names.map((n) => JSON.stringify(n.split(/\s+as\s+/)[0].trim())).join(",");
    const binds = names.map((n) => { const parts = n.split(/\s+as\s+/); return parts.length > 1 ? parts[0].trim() + ": " + parts[1].trim() : n; }).join(", ");
    return "const __mod = __importNamed(\"" + mod + "\", [" + checks + "]); const " + def + " = __mod.default !== undefined ? __mod.default : __mod; const { " + binds + " } = __mod;";
  });
  src = src.replace(/^[ \t]*import\s+\*\s+as\s+([A-Za-z_$][\w$]*)\s+from\s+["']([^"']+)["'];?[ \t]*$/gm, "const $1 = __importNamed(\"$2\", []);");
  src = src.replace(/^[ \t]*import\s+\{([^}]*)\}\s+from\s+["']([^"']+)["'];?[ \t]*$/gm, (m, named, mod) => {
    const names = named.split(",").map((s) => s.trim()).filter(Boolean);
    const checks = names.map((n) => JSON.stringify(n.split(/\s+as\s+/)[0].trim())).join(",");
    const binds = names.map((n) => { const parts = n.split(/\s+as\s+/); return parts.length > 1 ? parts[0].trim() + ": " + parts[1].trim() : n; }).join(", ");
    return "const { " + binds + " } = __importNamed(\"" + mod + "\", [" + checks + "]);";
  });
  src = src.replace(/^[ \t]*import\s+([A-Za-z_$][\w$]*)\s+from\s+["']([^"']+)["'];?[ \t]*$/gm,
    "const $1 = (() => { const __mod = __importNamed(\"$2\", []); return __mod.default !== undefined ? __mod.default : __mod; })();");
  src = src.replace(/\bimport\s*\(\s*(["'][^"']*["'])\s*\)/g, "__importModule($1)");
  /* redeclarable top-level declarations persist on the context */
  src = src.replace(/^([ \t]*)(?:let|const|var)\s+([A-Za-z_$][\w$]*)\s*=/gm, "$1globalThis.$2 =");
  src = src.replace(/^([ \t]*)(?:let|const|var)\s+([A-Za-z_$][\w$]*)\s*;/gm, "$1globalThis.$2 = globalThis.$2;");
  src = src.replace(/^([ \t]*)function\s+([A-Za-z_$][\w$]*)\s*\(/gm, "$1globalThis.$2 = function $2(");
  src = src.replace(/^([ \t]*)class\s+([A-Za-z_$][\w$]*)/gm, "$1globalThis.$2 = class $2");
  return src;
}
function wrap(code) {
  const src = transform(code);
  const AsyncFunction = Object.getPrototypeOf(async function () {}).constructor;
  try { new AsyncFunction(src); } catch (e) { return { error: e }; }
  if (/\breturn\b/.test(src)) return { src };
  try { new AsyncFunction("return (" + src + "\n)"); return { src: "return (" + src + "\n)" }; } catch (e) {}
  const lines = src.split("\n");
  for (let i = lines.length - 1; i >= 0; i--) {
    const line = lines[i].trim();
    if (!line || line.startsWith("//")) continue;
    if (/^(if|for|while|switch|try|catch|finally|else|do|throw|var|function|class|}|;)/.test(line)) break;
    const candidate = [...lines.slice(0, i), "return (" + lines[i].replace(/;\s*$/, "") + ")", ...lines.slice(i + 1)].join("\n");
    try { new AsyncFunction(candidate); return { src: candidate }; } catch (e) { break; }
  }
  return { src };
}
function diagOf(e) {
  const message = e && e.message ? String(e.message) : String(e);
  let kind = "ExecutionFailure";
  if (e && e.__kind) kind = e.__kind;
  else if (e instanceof SyntaxError) kind = "ParseError";
  const m = /<program>:(\d+):(\d+)/.exec(e && e.stack ? e.stack : "");
  return { kind, message, line: m ? Number(m[1]) : undefined, column: m ? Number(m[2]) : undefined,
           suggestions: e && e.__suggestions ? e.__suggestions : [] };
}
async function runEval(params) {
  let session;
  if (params.repl && sessions.has(params.sessionID)) session = sessions.get(params.sessionID);
  else { session = makeContext({ sessionID: params.sessionID, inputs: params.inputs, agents: params.agents, full: params.full, seed: params.seed }); if (params.repl) sessions.set(params.sessionID, session); }
  session.api.resetLogs();
  session.api.setInputs(JSON.stringify(params.inputs || {}));
  if (params.bindings) session.api.restoreJson(JSON.stringify(params.bindings), params.blobs ? JSON.stringify(params.blobs) : undefined);
  const wrapped = wrap(params.code);
  if (wrapped.error) return { ok: false, error: diagOf(wrapped.error), logs: JSON.parse(session.api.logsJson()) };
  try {
    const script = new vm.Script("(async () => {\n" + wrapped.src + "\n})()", { filename: "<program>" });
    let value = await script.runInContext(session.ctx);
    session.api.noteCell();
    if (value === undefined) value = null;
    JSON.stringify(value);
    return { ok: true, value, logs: JSON.parse(session.api.logsJson()) };
  } catch (e) {
    session.api.noteCell();
    if (e instanceof TypeError && /circular|BigInt/.test(e.message)) return { ok: false, error: { kind: "InvalidDataValue", message: e.message, suggestions: [] }, logs: JSON.parse(session.api.logsJson()) };
    return { ok: false, error: diagOf(e), logs: JSON.parse(session.api.logsJson()) };
  }
}
function snapshotOf(sessionID) {
  const session = sessions.get(sessionID);
  if (!session) return { bindings: {}, info: [] };
  return JSON.parse(session.api.snapshotJson());
}
async function handle(msg) {
  try {
    let result;
    if (msg.method === "eval") result = await runEval(msg.params);
    else if (msg.method === "compile") {
      const wrapped = wrap(msg.params.code);
      result = wrapped.error ? { ok: false, error: diagOf(wrapped.error) } : { ok: true };
    } else if (msg.method === "snapshot") result = snapshotOf(msg.params.sessionID);
    else if (msg.method === "restore") {
      const session = makeContext({ sessionID: msg.params.sessionID, inputs: {}, agents: msg.params.agents, full: msg.params.full, seed: msg.params.seed });
      session.api.restoreJson(JSON.stringify(msg.params.bindings || {}), msg.params.blobs ? JSON.stringify(msg.params.blobs) : undefined);
      sessions.set(msg.params.sessionID, session);
      result = { ok: true };
    } else if (msg.method === "bindings") result = { names: Object.keys(snapshotOf(msg.params.sessionID).bindings), info: snapshotOf(msg.params.sessionID).info };
    else if (msg.method === "drop") { sessions.delete(msg.params.sessionID); result = { ok: true }; }
    else if (msg.method === "trim") {
      const session = sessions.get(msg.params.sessionID);
      result = session ? JSON.parse(session.api.trimJson(!!msg.params.all)) : { unloaded: [], skipped: [], reloads: 0 };
    } else if (msg.method === "blobs") {
      const blobs = {};
      for (const [hash, text] of blobStore) blobs[hash] = Buffer.from(text, "utf8").toString("base64");
      result = { blobs };
    }
    else result = { ok: false, error: { kind: "ExecutionFailure", message: "unknown method " + msg.method, suggestions: [] } };
    send({ id: msg.id, result });
  } catch (e) { send({ id: msg.id, result: { ok: false, error: diagOf(e), logs: [] } }); }
}
process.stdin.setEncoding("utf8");
process.stdin.on("data", (chunk) => {
  buffer += chunk;
  let idx;
  while ((idx = buffer.indexOf("\n")) >= 0) {
    const line = buffer.slice(0, idx); buffer = buffer.slice(idx + 1);
    if (!line.trim()) continue;
    const msg = JSON.parse(line);
    if (msg.reverseId !== undefined && pending.has(msg.reverseId)) {
      const p = pending.get(msg.reverseId); pending.delete(msg.reverseId);
      if (msg.error) { const e = new Error(msg.error.message); e.__kind = msg.error.kind; e.__suggestions = msg.error.suggestions || []; p.reject(e); }
      else p.resolve(msg.result);
    } else if (msg.id !== undefined) handle(msg);
  }
});
process.on("unhandledRejection", () => {});
process.stdin.on("end", () => process.exit(0));
send({ ready: true });
|host}

(* ---------- subprocess host ---------- *)

(* One admitted host call of a run, journaled so a suspended run can
   resume by replay: completed calls return their recorded outcome,
   queued idempotent calls rerun with the same key, started durable
   calls reconnect through wait(data). *)
type call_phase =
  | Running_blocking (* plain tool/search/agent/fetch write/durable start *)
  | Running_idempotent
  | Durable_started of Message.json
  | Settled of (Message.json, diagnostic) result

type journal_entry = {
  seq : int;
  key : string;
  display : string; (* tools.x.y / search / fetch / agent / llm *)
  name : string; (* tool path, or search/fetch/agent/llm/agent.start *)
  method_name : string;
  input : Message.json;
  counted : bool; (* burns maxToolCalls: tools and search *)
  durable : bool;
  mutable phase : call_phase;
  mutable cancel_done : bool;
  (* Hooks fire once per logical call across suspend/resume. *)
  mutable before_done : bool;
  mutable after_done : bool;
}

type run_state = {
  run_id : string;
  mutex : Mutex.t;
  mutable next_seq : int;
  mutable journal : journal_entry list;
  mutable admitted : int;
  replay : (int, journal_entry) Hashtbl.t;
  mutable detached : bool; (* suspended or interrupted: discard outcomes *)
}

let make_run_state ~run_id ?(admitted = 0) ?(journal = []) () =
  let replay = Hashtbl.create 16 in
  List.iter (fun entry -> Hashtbl.replace replay entry.seq entry) journal;
  {
    run_id;
    mutex = Mutex.create ();
    next_seq = 0;
    journal;
    admitted;
    replay;
    detached = false;
  }

let with_run_lock run f =
  Mutex.lock run.mutex;
  match f () with
  | value ->
      Mutex.unlock run.mutex;
      value
  | exception e ->
      Mutex.unlock run.mutex;
      raise e

(* fetch.ts fetchOpencode request/response: method, headers (after
   x-opencode-directory injection in cli), body; the in-process API
   answers with its real status/headers/body. *)
type api_request = {
  api_method : string;
  api_path : string;
  api_headers : (string * string) list;
  api_body : string option;
}

type api_response = {
  api_status : int;
  api_status_text : string;
  api_response_headers : (string * string) list;
  api_response_body : string;
}

type api_fn = api_request -> (api_response, diagnostic) result

type host = {
  mutable pid : int;
  mutable stdin : Unix.file_descr;
  mutable stdout : Unix.file_descr;
  mutable next_id : int;
  mutable buffer : string;
  entries : tool_entry list;
  handler : handler;
  mutable limits : limits;
  mutable calls : tool_call_record list;
  mutable call_count : int;
  api : api_fn option;
  runtime : string;
  write_mutex : Mutex.t;
  kinds : (string, call_kind) Hashtbl.t;
  mutable current_run : run_state option;
  mutable seed : int;
  mutable hooks : hooks;
  snapshot_hooks : (string, snapshot_hook) Hashtbl.t;
  mutable agent_durable : agent_durable option;
  (* fetch.ts permission: initial ask (webfetch, save=site) and
     per-redirect assertNotDenied. None = no permission service
     wired (tests); cli wires both from the session policy. *)
  mutable fetch_authorize :
    (url:string -> save:string list -> (unit, string) result) option;
  mutable fetch_assert_not_denied :
    (url:string -> redirected_from:string -> (unit, string) result) option;
  (* fetch.ts fetchOpencode: checked as the shell command
     `opencode api <method> <path>`, save ["opencode *"]. *)
  mutable api_authorize :
    (url:string ->
    method_:string ->
    path:string ->
    (unit, string) result)
    option;
  (* bun.ts: Bun.file/Bun.write/Glob ask through FileAccess +
     permission (read for open/scan, edit for write/delete,
     external_directory outside the project). None = no permission
     service wired (tests); cli wires it from the session policy. *)
  mutable file_authorize :
    (action:string -> path:string -> (unit, string) result) option;
  (* diffs.ts collector for the current execute run; reset by
     execute_tool, read back into the result metadata.files. *)
  mutable diffs : diff_collector;
}

(* Tool kinds by path: read and websearch are idempotent in the
   original registry; everything else is plain until registered. *)
let default_tool_kind path =
  match path with "read" | "websearch" -> Idempotent | _ -> Plain

let tool_kind host path =
  match Hashtbl.find_opt host.kinds path with
  | Some kind -> kind
  | None -> default_tool_kind path

let set_tool_kind host path kind = Hashtbl.replace host.kinds path kind

let set_hooks host hooks = host.hooks <- hooks

let set_snapshot_hook host name hook =
  Hashtbl.replace host.snapshot_hooks name hook

let set_agent_durable host durable = host.agent_durable <- Some durable

let set_fetch_permission host ~authorize ~assert_not_denied ?api_authorize () =
  host.fetch_authorize <- Some authorize;
  host.fetch_assert_not_denied <- Some assert_not_denied;
  (match api_authorize with
  | Some authorize -> host.api_authorize <- Some authorize
  | None -> ())

let set_file_authorize host authorize = host.file_authorize <- Some authorize

let find_in_path name =
  match Sys.getenv_opt "PATH" with
  | None -> None
  | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             let candidate = Filename.concat dir name in
             if Sys.file_exists candidate then Some candidate else None)

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + written)
  in
  go 0

let send_json host json =
  Mutex.lock host.write_mutex;
  (try write_all host.stdin (Json.to_string json ^ "\n") with _ -> ());
  Mutex.unlock host.write_mutex

let read_line host ~deadline =
  let rec find_newline () =
    match String.index_opt host.buffer '\n' with
    | Some i ->
        let line = String.sub host.buffer 0 i in
        host.buffer <-
          String.sub host.buffer (i + 1) (String.length host.buffer - i - 1);
        Some line
    | None ->
        let timeout = deadline -. Unix.gettimeofday () in
        if timeout <= 0. then None
        else
          let ready, _, _ = Unix.select [ host.stdout ] [] [] timeout in
          if ready = [] then None
          else
            let chunk = Bytes.create 65536 in
            let n = Unix.read host.stdout chunk 0 (Bytes.length chunk) in
            if n = 0 then None
            else (
              host.buffer <- host.buffer ^ Bytes.sub_string chunk 0 n;
              find_newline ())
  in
  find_newline ()

(* 0.1.13: the JS host is legacy and starts lazily — creating a
   codemode host must not need Bun/Node installed, because OCaml
   programs (the default tool-call language) run in-process via
   Codemode_ocaml. pid = -1 marks "no JS host process yet". *)
let spawn ?runtime ~entries ~handler ?(limits = no_limits) ?api () =
  validate_limits limits;
  let runtime =
    match runtime with
    | Some r -> r
    | None -> (
        match Bun_path.find () with
        | Some _ -> "bun"
        | None -> "node")
  in
  let host =
    {
      pid = -1;
      stdin = Unix.stdin;
      stdout = Unix.stdout;
      next_id = 1;
      buffer = "";
      entries;
      handler;
      limits;
      calls = [];
      call_count = 0;
      api;
      runtime;
      write_mutex = Mutex.create ();
      kinds = Hashtbl.create 8;
      current_run = None;
      seed = 1;
      hooks = no_hooks;
      snapshot_hooks = Hashtbl.create 4;
      agent_durable = None;
      fetch_authorize = None;
      fetch_assert_not_denied = None;
      api_authorize = None;
      file_authorize = None;
      diffs = make_diff_collector ();
    }
  in
  host

let shutdown host =
  if host.pid > 0 then begin
    (try Unix.close host.stdin with _ -> ());
    (try Unix.kill host.pid Sys.sigterm with _ -> ());
    (try Unix.close host.stdout with _ -> ());
    (try ignore (Unix.waitpid [] host.pid) with _ -> ());
    host.pid <- -1
  end

let kill_host host =
  if host.pid > 0 then begin
    (try Unix.kill host.pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [ Unix.WNOHANG ] host.pid) with _ -> ());
    host.pid <- -1
  end

(* Replace a killed host process in place (same entries/handler/
   limits/kinds), so a timed-out execute leaves a usable runtime. *)
let respawn_host host =
  let program =
    match
      if host.runtime = "bun" then Bun_path.find ()
      else find_in_path host.runtime
    with
    | Some p -> p
    | None -> host.runtime
  in
  let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
  let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process program [| program; "-e"; host_script |] stdin_read
      stdout_write Unix.stderr
  in
  Unix.close stdin_read;
  Unix.close stdout_write;
  if host.pid > 0 then begin
    (try Unix.close host.stdin with _ -> ());
    (try Unix.close host.stdout with _ -> ())
  end;
  host.pid <- pid;
  host.stdin <- stdin_write;
  host.stdout <- stdout_read;
  host.buffer <- "";
  (* preserve current_run: lazy first start happens inside request,
     after execute installed the run *)
  ignore (read_line host ~deadline:(Unix.gettimeofday () +. 10.))

let diagnostic_json d =
  Json.Object
    [
      ("kind", Json.String d.kind);
      ("message", Json.String d.message);
      ( "suggestions",
        Json.Array (List.map (fun s -> Json.String s) d.suggestions) );
    ]

let reverse_result host reverse_id outcome =
  match outcome with
  | Ok value ->
      send_json host
        (Json.Object
           [
             ("reverseId", Json.Number (string_of_int reverse_id));
             ("result", json_of_message value);
           ])
  | Error d ->
      send_json host
        (Json.Object
           [
             ("reverseId", Json.Number (string_of_int reverse_id));
             ("error", diagnostic_json d);
           ])

(* tools["a-b"].work display for a dotted path. *)
let tool_display path =
  let ident segment =
    segment <> ""
    && (let c = segment.[0] in
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$')
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z')
           || (c >= 'A' && c <= 'Z')
           || (c >= '0' && c <= '9')
           || c = '_' || c = '$')
         segment
  in
  "tools"
  ^ String.concat ""
      (List.map
         (fun segment ->
           if ident segment then "." ^ segment
           else "[\"" ^ String.escaped segment ^ "\"]")
         (String.split_on_char '.' path))

let field_of params name =
  match params with
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field params name =
  match field_of params name with Some (Message.String s) -> s | _ -> ""

(* Classify a reverse call: display, name, counted, initial phase
   kind. Fetch is journaled at fetch_begin; fetch_end settles it. *)
let classify host method_name params =
  match method_name with
  | "tool" ->
      let path = string_field params "path" in
      (tool_display path, path, true, tool_kind host path)
  | "search" -> ("search", "search", true, Plain)
  | "llm" -> ("llm", "llm", false, Idempotent)
  | "agent" -> ("agent", "agent", false, Plain)
  | "agent_start" -> ("agent.start", "agent.start", false, Plain)
  | "worker" -> ("agent.start", "agent.start", false, Plain)
  | "bun_write" -> ("write", "Bun.write", false, Plain)
  | "bun_glob" -> ("glob", "Bun.Glob", false, Plain)
  | "bun_file_text" | "bun_file_bytes" | "bun_file_exists"
  | "bun_file_stat" ->
      ("read", "Bun.file", false, Plain)
  | "bun_file_delete" -> ("Bun", "Bun.delete", false, Plain)
  | "fetch_begin" ->
      let method_ = string_field params "method" in
      let kind =
        if method_ = "GET" || method_ = "HEAD" then Idempotent else Plain
      in
      ("fetch", "fetch", false, kind)
  | other -> (other, other, false, Plain)

let journal_input method_name params =
  match method_name with
  | "tool" -> Option.value (field_of params "input") ~default:(Message.Object [])
  | "search" -> Option.value (field_of params "input") ~default:Message.Null
  | _ -> params

(* tool.ts displayInput: empty object shows nothing, a non-object
   wraps as {input}. *)
let display_input = function
  | Message.Object [] -> None
  | Message.Object _ as input -> Some input
  | Message.Null -> None
  | other -> Some (Message.Object [ ("input", other) ])

(* tool.ts capInput: each string keeps a 16000-char head, past the
   1M row budget a 200-char preview; shown counts kept chars. *)
let row_string_chars = 16_000
let row_budget_chars = 1_000_000
let row_preview_chars = 200

let cap_input shown input =
  let rec cap = function
    | Message.String value ->
        let limit =
          if !shown < row_budget_chars then row_string_chars
          else row_preview_chars
        in
        shown := !shown + min (String.length value) limit;
        if String.length value > limit then
          Message.String
            (String.sub value 0 limit
            ^ Printf.sprintf "\u{2026} [%d more chars]"
                (String.length value - limit))
        else Message.String value
    | Message.Array items -> Message.Array (List.map cap items)
    | Message.Object fields ->
        Message.Object (List.map (fun (k, v) -> (k, cap v)) fields)
    | other -> other
  in
  cap input

(* progressHooks start/settle: every inner call row change publishes
   progress (throttled by the execute publisher), not only diffs. *)
let record_call host _entry _status = notify_diff_changed host.diffs

(* toolCalls in admission order, from the journal. Extension rows
   (tool.ts progressHooks extension.before): fetch/agent/agent.start/
   llm and every bun call get a row with their display input; other
   host calls stay out. Input caps share one shown budget across
   rows in start order (capInput shown). *)
let row_of_entry shown entry =
  let status =
    match entry.phase with
    | Settled (Ok _) -> "completed"
    | Settled (Error diagnostic)
      when diagnostic.message = "interrupted" ->
        "interrupted"
    | Settled (Error _) -> "error"
    | Running_blocking | Running_idempotent | Durable_started _ ->
        "running"
  in
  let row name input =
    Some
      {
        name;
        status;
        input = Option.map (cap_input shown) input;
      }
  in
  let args =
    match field_of entry.input "args" with
    | Some (Message.Array items) -> items
    | _ -> []
  in
  match entry.method_name with
  | "tool" | "search" ->
      row entry.name (display_input entry.input)
  | "fetch_begin" ->
      let method_ =
        let given = string_field entry.input "method" in
        String.uppercase_ascii (if given = "" then "GET" else given)
      in
      row "fetch"
        (Some
           (Message.Object
              [
                ("method", Message.String method_);
                ("url", Message.String (string_field entry.input "url"));
              ]))
  | "agent" | "llm" | "agent_start" | "worker" ->
      row entry.name
        (Some (Message.Object (Codemode.agents_display entry.name args)))
  | "bun_write" ->
      row "write"
        (Some
           (Message.Object
              [ ("path", Message.String (string_field entry.input "path")) ]))
  | "bun_glob" ->
      row "glob"
        (Some
           (Message.Object
              [
                ( "pattern",
                  Message.String (string_field entry.input "pattern") );
              ]))
  | "bun_file_text" | "bun_file_bytes" | "bun_file_exists"
  | "bun_file_stat" ->
      row "read"
        (Some
           (Message.Object
              [ ("path", Message.String (string_field entry.input "path")) ]))
  | "bun_file_delete" ->
      row "Bun"
        (Some
           (Message.Object
              [
                ("method", Message.String "delete");
                ("path", Message.String (string_field entry.input "path"));
              ]))
  | _ -> None

let calls_of_run run =
  with_run_lock run (fun () ->
      let shown = ref 0 in
      List.filter_map (row_of_entry shown) run.journal)

(* The hook invocation for a journaled call, reconstructed from the
   entry so a resumed call arrives with the same key. Worker handle
   methods are functions inside a result and fire no hooks. *)
let invocation_of entry =
  let args_of () =
    match field_of entry.input "args" with
    | Some (Message.Array items) -> items
    | _ -> []
  in
  match entry.method_name with
  | "tool" | "search" ->
      `Tool { name = entry.name; input = entry.input; key = entry.key }
  | "fetch_begin" ->
      let init =
        Message.Object
          (List.filter_map
             (fun name ->
               match field_of entry.input name with
               | Some Message.Null | None -> None
               | Some value -> Some (name, value))
             [ "method"; "headers"; "redirect"; "body" ])
      in
      `Extension
        {
          extension = "fetch";
          name = "fetch";
          args = [ Message.String (string_field entry.input "url"); init ];
          key = entry.key;
        }
  | "agent" ->
      `Extension
        { extension = "agents"; name = "agent"; args = args_of (); key = entry.key }
  | "llm" ->
      `Extension
        { extension = "agents"; name = "llm"; args = args_of (); key = entry.key }
  | "agent_start" ->
      `Extension
        {
          extension = "agents";
          name = "agent.start";
          args = args_of ();
          key = entry.key;
        }
  | "bun_write" | "bun_glob" | "bun_file_text" | "bun_file_bytes"
  | "bun_file_exists" | "bun_file_stat" | "bun_file_delete" ->
      `Extension
        {
          extension = "bun";
          name = entry.name;
          args =
            [
              Message.String
                (let path = string_field entry.input "path" in
                 if path <> "" then path
                 else string_field entry.input "pattern");
            ];
          key = entry.key;
        }
  | _ -> `None

(* Fire [before] once per logical call. The key is recorded only
   once [before] succeeds; a failing [before] denies the call and
   [after] does not fire for it. *)
let fire_before host entry =
  if entry.before_done then Ok ()
  else
    let result =
      match invocation_of entry with
      | `Tool call -> (
          match host.hooks.tool_before with
          | None -> Ok ()
          | Some before -> (
              match before call with
              | Ok () -> Ok ()
              | Error message -> Error (diagnostic "ToolFailure" message)))
      | `Extension call -> (
          match host.hooks.extension_before with
          | None -> Ok ()
          | Some before -> (
              match before call with
              | Ok () -> Ok ()
              | Error message ->
                  Error (diagnostic "ExecutionFailure" message)))
      | `None -> Ok ()
    in
    (match result with
    | Ok () -> entry.before_done <- true
    | Error _ -> entry.after_done <- true);
    result

let fire_after host entry result =
  if not entry.after_done then (
    entry.after_done <- true;
    try
      match invocation_of entry with
      | `Tool call -> (
          match host.hooks.tool_after with
          | Some after -> after call result
          | None -> ())
      | `Extension call -> (
          match host.hooks.extension_after with
          | Some after -> after call result
          | None -> ())
      | `None -> ()
    with _ -> ())

(* Settle an entry with its outcome unless the run detached
   (suspended/interrupted) while it ran: a detached idempotent or
   durable call fires no completion and its outcome is discarded. *)
let settle host run entry outcome =
  let detached =
    with_run_lock run (fun () ->
        match entry.phase with
        | Settled _ -> true
        | _ ->
            if run.detached then true
            else (
              entry.phase <- Settled outcome;
              false))
  in
  if not detached then (
    record_call host entry
      (match outcome with Ok _ -> "completed" | Error _ -> "error");
    (* fetch settles at fetch_end, so its after fires there, not at
       fetch_begin's pending marker. *)
    let pending_fetch =
      entry.method_name = "fetch_begin"
      && (match outcome with
         | Ok (Message.Object fields) -> List.mem_assoc "seq" fields
         | _ -> false)
    in
    if not pending_fetch then
      fire_after host entry
        (match outcome with
        | Ok value -> Success_result value
        | Error d -> Failure_result d))

(* bun.ts host operations: permission first (read/edit through
   FileAccess in cli), then the filesystem work here, so the guest
   never touches fs directly for async Bun APIs. Errors keep
   Node's code/syscall/path shape in the message. *)
let bun_authorize host ~action ~path =
  match host.file_authorize with
  | None -> Ok ()
  | Some authorize -> authorize ~action ~path

let bun_node_error syscall path exn =
  let code, message =
    match exn with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
        ("ENOENT", "no such file or directory")
    | Unix.Unix_error (Unix.EISDIR, _, _) ->
        ("EISDIR", "illegal operation on a directory")
    | Unix.Unix_error (Unix.ENOTDIR, _, _) ->
        ("ENOTDIR", "not a directory")
    | Unix.Unix_error (error, _, _) ->
        ("EIO", Unix.error_message error)
    | _ -> ("EIO", Printexc.to_string exn)
  in
  diagnostic "ExecutionFailure"
    (Printf.sprintf "%s: %s, %s '%s'" code message syscall path)

let bun_read_file path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () ->
      let buffer = Buffer.create 8192 in
      (try
         while true do
           Buffer.add_channel buffer channel 8192
         done
       with End_of_file -> ());
      Buffer.contents buffer)

let bun_slice params content =
  match field_of params "range" with
  | Some (Message.Object fields) ->
      let int_field name =
        match List.assoc_opt name fields with
        | Some (Message.Int n) -> n
        | Some (Message.Float f) -> int_of_float f
        | _ -> 0
      in
      let offset = max 0 (min (int_field "offset") (String.length content)) in
      let length =
        max 0 (min (int_field "length") (String.length content - offset))
      in
      String.sub content offset length
  | _ -> content

let bun_stat_json path =
  let stat = Unix.stat path in
  let type_ =
    match stat.Unix.st_kind with
    | Unix.S_DIR -> "directory"
    | Unix.S_REG -> "file"
    | Unix.S_LNK -> "symlink"
    | _ -> "other"
  in
  Message.Object
    [
      ("size", Message.Int stat.Unix.st_size);
      ("mtimeMs", Message.Float (stat.Unix.st_mtime *. 1000.));
      ("type", Message.String type_);
    ]

let rec bun_mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then ()
  else if Sys.file_exists dir then ()
  else (
    bun_mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o777 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

let bun_call host method_name params =
  let path = string_field params "path" in
  let run ~action ~syscall body =
    match bun_authorize host ~action ~path with
    | Error message -> Error (diagnostic "ExecutionFailure" message)
    | Ok () -> (
        try Ok (body ())
        with exn -> Error (bun_node_error syscall path exn))
  in
  match method_name with
  | "bun_file_text" ->
      run ~action:"read" ~syscall:"open" (fun () ->
          let content = bun_slice params (bun_read_file path) in
          let content =
            if
              String.length content >= 3
              && String.sub content 0 3 = "\xef\xbb\xbf"
            then String.sub content 3 (String.length content - 3)
            else content
          in
          Message.String content)
  | "bun_file_bytes" ->
      run ~action:"read" ~syscall:"open" (fun () ->
          Message.String
            (Catalog_fetch.base64_encode
               (bun_slice params (bun_read_file path))))
  | "bun_file_exists" ->
      run ~action:"read" ~syscall:"access" (fun () ->
          Message.Bool
            (try (Unix.stat path).Unix.st_kind = Unix.S_REG
             with _ -> false))
  | "bun_file_stat" ->
      run ~action:"read" ~syscall:"stat" (fun () -> bun_stat_json path)
  | "bun_file_delete" ->
      (* bun.ts remove: mutation lock held, change recorded
         without counts (no diff is built). *)
      with_mutation_lock path (fun () ->
          run ~action:"edit" ~syscall:"unlink" (fun () ->
              if (Unix.stat path).Unix.st_kind = Unix.S_DIR then
                raise (Unix.Unix_error (Unix.EISDIR, "unlink", path));
              Unix.unlink path;
              record_diff host.diffs
                {
                  file = path;
                  status = "deleted";
                  additions = None;
                  deletions = None;
                  patch = None;
                };
              Message.Null))
  | "bun_write" ->
      (* bun.ts put: mutation lock from reading the file to writing
         it; the diff built for the change is recorded (append
         counts only what it adds, without reading the file). *)
      with_mutation_lock path (fun () ->
          run ~action:"edit" ~syscall:"open" (fun () ->
              let create_path =
                field_of params "createPath" <> Some (Message.Bool false)
              in
              let append =
                field_of params "append" = Some (Message.Bool true)
              in
              let existed = Sys.file_exists path in
              let before =
                if append || not existed then ""
                else try bun_read_file path with _ -> ""
              in
              if create_path then bun_mkdir_p (Filename.dirname path);
              let data = string_field params "data" in
              let data =
                if field_of params "dataBase64" = Some (Message.Bool true)
                then
                  Option.value (Catalog_fetch.base64_decode data)
                    ~default:""
                else data
              in
              let flags =
                [ Open_wronly; Open_creat; Open_binary ]
                @ if append then [ Open_append ] else [ Open_trunc ]
              in
              let channel = open_out_gen flags 0o666 path in
              Fun.protect
                ~finally:(fun () -> close_out_noerr channel)
                (fun () -> output_string channel data);
              let status = if existed then "modified" else "added" in
              (if append then
                 let lines =
                   if data = "" then 0
                   else
                     let count =
                       String.fold_left
                         (fun acc c -> if c = '\n' then acc + 1 else acc)
                         1 data
                     in
                     if data.[String.length data - 1] = '\n' then count - 1
                     else count
                 in
                 record_diff host.diffs
                   {
                     file = path;
                     status;
                     additions = Some lines;
                     deletions = Some 0;
                     patch = None;
                   }
               else
                 let diff =
                   Tool_edit.file_diff
                     ~status:
                       (if existed then Tool_edit.Modified
                        else Tool_edit.Added)
                     path before data
                 in
                 if
                   not
                     (existed && diff.additions = 0 && diff.deletions = 0)
                 then
                   record_diff host.diffs
                     {
                       file = path;
                       status;
                       additions = Some diff.additions;
                       deletions = Some diff.deletions;
                       patch = Some diff.patch;
                     });
              Message.Int (String.length data)))
  | "bun_glob" ->
      let cwd = string_field params "cwd" in
      let cwd = if cwd = "" then "." else cwd in
      (match bun_authorize host ~action:"read" ~path:cwd with
      | Error message -> Error (diagnostic "ExecutionFailure" message)
      | Ok () -> (
          try
            let dot = field_of params "dot" = Some (Message.Bool true) in
            let entries = ref [] in
            let rec walk dir prefix =
              let names =
                try Sys.readdir dir with _ -> if prefix = "" then raise Exit else [||]
              in
              Array.iter
                (fun name ->
                  let rel = if prefix = "" then name else prefix ^ "/" ^ name in
                  let full = Filename.concat dir name in
                  let kind =
                    try (Unix.lstat full).Unix.st_kind with _ -> Unix.S_REG
                  in
                  let type_ =
                    match kind with
                    | Unix.S_LNK -> "symlink"
                    | Unix.S_DIR -> "directory"
                    | _ -> "file"
                  in
                  entries :=
                    Message.Object
                      [
                        ("path", Message.String rel);
                        ("type", Message.String type_);
                      ]
                    :: !entries;
                  if
                    type_ = "directory"
                    && (dot || not (String.length name > 0 && name.[0] = '.'))
                  then walk full rel)
                names
            in
            walk cwd "";
            Ok (Message.Array (List.rev !entries))
          with exn -> Error (bun_node_error "scandir" cwd exn)))
  | other ->
      Error (diagnostic "ExecutionFailure" ("unknown reverse method " ^ other))

let execute_call host run entry method_name params =
  let outcome =
    match method_name with
    | "tool" -> (
        let path = entry.name in
        if not (List.exists (fun e -> e.path = path) host.entries) then
          Error (unknown_tool host.entries path)
        else
          let tool = List.find (fun e -> e.path = path) host.entries in
          let input =
            if tool.freeform then
              match entry.input with
              | Message.String s -> Message.Object [ ("input", Message.String s) ]
              | other -> other
            else entry.input
          in
          match tool_kind host path with
          | Durable phases -> (
              match phases.start ~key:entry.key input with
              | Error d -> Error d
              | Ok data ->
                  let detached =
                    with_run_lock run (fun () ->
                        entry.phase <- Durable_started data;
                        run.detached)
                  in
                  if detached then (
                    (* Suspended while start ran is refused, so this is
                       an interrupt/end: cancel the started work. *)
                    let cancel =
                      with_run_lock run (fun () ->
                          if entry.cancel_done then false
                          else (
                            entry.cancel_done <- true;
                            true))
                    in
                    if cancel then (try phases.cancel data with _ -> ());
                    Error (diagnostic "ExecutionFailure" "interrupted"))
                  else phases.wait ~key:entry.key data)
          | Plain | Idempotent -> host.handler.call_tool path input)
    | "search" -> Ok (search host.entries entry.input)
    | ( "bun_file_text" | "bun_file_bytes" | "bun_file_exists"
      | "bun_file_stat" | "bun_file_delete" | "bun_write" | "bun_glob" ) ->
        bun_call host method_name params
    | "fetch_begin" -> (
        let url = Codemode_fetch.strip_fragment (string_field params "url") in
        if String.length url >= 11 && String.sub url 0 11 = "opencode://" then
          match Codemode.api_path url with
          | Error message -> Error (diagnostic "ExecutionFailure" message)
          | Ok path -> (
              (* fetchOpencode: shell permission for the equivalent
                 `opencode api` command, before the request runs;
                 Corrected feedback reaches the program as the
                 rejection message (cli formats it). *)
              let authorized =
                match host.api_authorize with
                | None -> Ok ()
                | Some authorize ->
                    let method_ =
                      let given = string_field params "method" in
                      String.uppercase_ascii
                        (if given = "" then "GET" else given)
                    in
                    authorize ~url ~method_ ~path
              in
              match authorized with
              | Error message ->
                  Error (diagnostic "ExecutionFailure" message)
              | Ok () -> (
                  match host.api with
                  | Some api -> (
                      let method_ =
                        let given = string_field params "method" in
                        String.uppercase_ascii
                          (if given = "" then "GET" else given)
                      in
                      let headers =
                        match field_of params "headers" with
                        | Some (Message.Array pairs) ->
                            List.filter_map
                              (function
                                | Message.Array
                                    [ Message.String name; Message.String value ] ->
                                    Some (name, value)
                                | _ -> None)
                              pairs
                        | Some (Message.Object fields) ->
                            List.filter_map
                              (fun (name, value) ->
                                match value with
                                | Message.String value -> Some (name, value)
                                | _ -> None)
                              fields
                        | _ -> []
                      in
                      let body =
                        if method_ = "GET" || method_ = "HEAD" then None
                        else
                          match field_of params "body" with
                          | Some (Message.String body) ->
                              Some
                                (if
                                   field_of params "bodyBase64"
                                   = Some (Message.Bool true)
                                 then
                                   Option.value
                                     (Catalog_fetch.base64_decode body)
                                     ~default:""
                                 else body)
                          | _ -> None
                      in
                      match
                        api
                          {
                            api_method = method_;
                            api_path = path;
                            api_headers = headers;
                            api_body = body;
                          }
                      with
                      | Ok response ->
                          Ok
                            (Message.Object
                               [
                                 ( "api",
                                   Message.Object
                                     [
                                       ( "status",
                                         Message.Int response.api_status );
                                       ( "statusText",
                                         Message.String
                                           response.api_status_text );
                                       ("url", Message.String url);
                                       ("redirected", Message.Bool false);
                                       ( "headers",
                                         Message.Array
                                           (List.map
                                              (fun (name, value) ->
                                                Message.Array
                                                  [
                                                    Message.String name;
                                                    Message.String value;
                                                  ])
                                              response
                                                .api_response_headers) );
                                       ( "body",
                                         Message.String
                                           response.api_response_body );
                                     ] );
                               ])
                      | Error d -> Error d)
                  | None ->
                      Error
                        (diagnostic "ExecutionFailure"
                           Codemode.api_unavailable_message)))
        else
          match Codemode_fetch.validate_initial url with
          | Error message -> Error (diagnostic "ExecutionFailure" message)
          | Ok url -> (
              match host.fetch_authorize with
              | Some authorize -> (
                  match authorize ~url ~save:(Permission.site url) with
                  | Error message ->
                      Error (diagnostic "ExecutionFailure" message)
                  | Ok () ->
                      Ok (Message.Object [ ("seq", Message.Int entry.seq) ]))
              | None ->
                  Ok (Message.Object [ ("seq", Message.Int entry.seq) ])))
    | "agent" when host.agent_durable <> None -> (
        let durable = Option.get host.agent_durable in
        let args =
          match field_of params "args" with
          | Some (Message.Array items) -> items
          | _ -> []
        in
        match durable.agent_start args with
        | Error d -> Error d
        | Ok data ->
            let detached =
              with_run_lock run (fun () ->
                  entry.phase <- Durable_started data;
                  run.detached)
            in
            if detached then (
              let cancel =
                with_run_lock run (fun () ->
                    if entry.cancel_done then false
                    else (
                      entry.cancel_done <- true;
                      true))
              in
              if cancel then (try durable.agent_cancel data with _ -> ());
              Error (diagnostic "ExecutionFailure" "interrupted"))
            else durable.agent_wait data args)
    | "fetch_check" -> (
        let next = string_field params "url" in
        let from = string_field params "redirectedFrom" in
        match Codemode_fetch.validate_redirect ~from next with
        | Error message -> Error (diagnostic "ExecutionFailure" message)
        | Ok next -> (
            match host.fetch_assert_not_denied with
            | Some assert_not_denied -> (
                match assert_not_denied ~url:next ~redirected_from:from with
                | Error message ->
                    Error (diagnostic "ExecutionFailure" message)
                | Ok () -> Ok (Message.Object [ ("url", Message.String next) ]))
            | None -> Ok (Message.Object [ ("url", Message.String next) ])))
    | ("agent" | "llm" | "agent_start" | "worker") as kind -> (
        match host.handler.agents with
        | None ->
            Error
              (diagnostic "ExecutionFailure"
                 "agent() and llm() are not available in this session.")
        | Some agents ->
            let args =
              match field_of params "args" with
              | Some (Message.Array items) -> items
              | _ -> []
            in
            let wrap = function
              | Ok v -> Ok v
              | Error message -> Error (diagnostic "ToolFailure" message)
            in
            wrap
              (match kind with
              | "agent" -> agents.agent args
              | "llm" -> agents.llm args
              | "agent_start" -> agents.agent_start args
              | _ ->
                  let op = string_field params "op" in
                  let id = string_field params "id" in
                  agents.worker op (Message.String id :: args)))
    | other ->
        Error (diagnostic "ExecutionFailure" ("unknown reverse method " ^ other))
  in
  outcome

(* Handle one reverse call in its own thread so Promise.all calls run
   concurrently, as in the original. Admission (seq, journal, limit)
   happens in the request loop, in call order. *)
let handle_reverse host run entry method_name params reverse_id =
  let replayed =
    with_run_lock run (fun () ->
        match Hashtbl.find_opt run.replay entry.seq with
        | Some saved when saved == entry -> (
            match entry.phase with
            | Settled outcome -> Some outcome
            | Durable_started _ | Running_idempotent | Running_blocking ->
                None)
        | _ -> None)
  in
  let outcome =
    match replayed with
    | Some outcome ->
        (* Completed before the suspend: recorded outcome, no rerun,
           no second admission against maxToolCalls. *)
        if entry.counted then
          record_call host entry
            (match outcome with Ok _ -> "completed" | Error _ -> "error");
        (match (method_name, outcome) with
        | "fetch_begin", Ok (Message.Object fields)
          when not (List.mem_assoc "api" fields) ->
            Ok (Message.Object [ ("replayed", Message.Object fields) ])
        | _ -> outcome)
    | None -> (
        let saved_phase =
          with_run_lock run (fun () -> entry.phase)
        in
        match (method_name, saved_phase) with
        | "agent", Durable_started data -> (
            (* Resume reconnects through wait(data); start never reruns. *)
            match host.agent_durable with
            | Some durable ->
                let args =
                  match field_of entry.input "args" with
                  | Some (Message.Array items) -> items
                  | _ -> []
                in
                let outcome = durable.agent_wait data args in
                settle host run entry outcome;
                outcome
            | None ->
                Error
                  (diagnostic "ExecutionFailure"
                     "cannot resume because that function is no longer a \
                      durable function"))
        | "tool", Durable_started data -> (
            (* Resume reconnects through wait(data); start never reruns. *)
            match tool_kind host entry.name with
            | Durable phases ->
                let outcome = phases.wait ~key:entry.key data in
                settle host run entry outcome;
                outcome
            | Plain | Idempotent ->
                Error
                  (diagnostic "ExecutionFailure"
                     "cannot resume because that function is no longer a \
                      durable function"))
        | "fetch_begin", Settled _ -> assert false
        | _ ->
            let detached = with_run_lock run (fun () -> run.detached) in
            let outcome =
              if detached then
                Error (diagnostic "ExecutionFailure" "interrupted")
              else
                match fire_before host entry with
                | Error d -> Error d
                | Ok () -> execute_call host run entry method_name params
            in
            (* fetch_begin for a real HTTP request settles at fetch_end. *)
            let pending_fetch =
              method_name = "fetch_begin"
              && (match outcome with
                 | Ok (Message.Object fields) ->
                     List.mem_assoc "seq" fields
                 | _ -> false)
            in
            if not pending_fetch then settle host run entry outcome;
            outcome)
  in
  reverse_result host reverse_id outcome

let handle_fetch_end host run params reverse_id =
  let seq =
    match field_of params "seq" with Some (Message.Int n) -> n | _ -> -1
  in
  let entry =
    with_run_lock run (fun () ->
        List.find_opt (fun e -> e.seq = seq) run.journal)
  in
  (match entry with
  | Some entry ->
      let outcome =
        match field_of params "result" with
        | Some result -> Ok result
        | None ->
            let error =
              Option.value (field_of params "error") ~default:Message.Null
            in
            Error
              (diagnostic
                 (match field_of error "kind" with
                 | Some (Message.String k) -> k
                 | _ -> "ExecutionFailure")
                 (string_field error "message"))
      in
      settle host run entry outcome
  | None -> ());
  reverse_result host reverse_id (Ok Message.Null)

(* Admit a reverse call: assign its seq/key in call order, journal
   it, and enforce maxToolCalls. A call over the limit is not
   admitted and does not appear in toolCalls. *)
let admit host run method_name params =
  let display, name, counted, kind = classify host method_name params in
  let entry =
    with_run_lock run (fun () ->
      let seq = run.next_seq in
      run.next_seq <- seq + 1;
      match Hashtbl.find_opt run.replay seq with
      | Some saved ->
          (* Replay of a saved call: same entry, same key. *)
          saved
      | None ->
          let entry =
            {
              seq;
              key = run.run_id ^ ":" ^ string_of_int seq;
              display;
              name;
              method_name;
              input = journal_input method_name params;
              counted;
              durable =
                (match kind with Durable _ -> true | Plain | Idempotent -> false)
                || (method_name = "agent" && host.agent_durable <> None);
              phase =
                (match kind with
                | Idempotent -> Running_idempotent
                | Plain | Durable _ -> Running_blocking);
              cancel_done = false;
              before_done = false;
              after_done = false;
            }
          in
          run.journal <- run.journal @ [ entry ];
          entry)
  in
  (* progressHooks tool.before: the running row publishes at once
     (outside the run lock; the publisher reads rows under it). *)
  if counted || row_of_entry (ref 0) entry <> None then
    notify_diff_changed host.diffs;
  entry

let over_limit host run entry =
  entry.counted
  &&
  match host.limits.max_tool_calls with
  | None -> false
  | Some max ->
      with_run_lock run (fun () ->
          match Hashtbl.find_opt run.replay entry.seq with
          | Some saved when saved == entry -> false
          | _ ->
              if run.admitted >= max then (
                entry.phase <-
                  Settled
                    (Error
                       (diagnostic "ToolCallLimitExceeded"
                          (Printf.sprintf "Tool call limit of %d exceeded."
                             max)));
                run.journal <-
                  List.filter (fun e -> e.seq <> entry.seq) run.journal;
                true)
              else (
                run.admitted <- run.admitted + 1;
                host.call_count <- run.admitted;
                false))

let request host ~timeout_ms method_name params =
  if host.pid < 0 then respawn_host host;
  let id = host.next_id in
  host.next_id <- id + 1;
  send_json host
    (Json.Object
       [
         ("id", Json.Number (string_of_int id));
         ("method", Json.String method_name);
         ("params", json_of_message params);
       ]);
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  let rec loop () =
    match read_line host ~deadline with
    | None -> None
    | Some line -> (
        match Json.parse line with
        | Error _ -> loop ()
        | Ok msg -> (
            match Json.find "reverseId" msg with
            | Some (Json.Number raw) ->
                let reverse_id = int_of_string raw in
                let reverse_method =
                  match Json.find "method" msg with
                  | Some (Json.String m) -> m
                  | _ -> ""
                in
                let reverse_params =
                  match Json.find "params" msg with
                  | Some p -> message_of_json p
                  | None -> Message.Null
                in
                (match host.current_run with
                | Some run when reverse_method = "fetch_end" ->
                    ignore
                      (Thread.create
                         (fun () ->
                           handle_fetch_end host run reverse_params reverse_id)
                         ())
                | Some run ->
                    let entry = admit host run reverse_method reverse_params in
                    if over_limit host run entry then
                      reverse_result host reverse_id
                        (Error
                           (diagnostic "ToolCallLimitExceeded"
                              (Printf.sprintf
                                 "Tool call limit of %d exceeded."
                                 (Option.value host.limits.max_tool_calls
                                    ~default:0))))
                    else
                      ignore
                        (Thread.create
                           (fun () ->
                             handle_reverse host run entry reverse_method
                               reverse_params reverse_id)
                           ())
                | None ->
                    reverse_result host reverse_id
                      (Error
                         (diagnostic "ExecutionFailure"
                            "Code Mode host call outside a run.")));
                loop ()
            | _ -> (
                match Json.find "id" msg with
                | Some (Json.Number raw) when int_of_string raw = id ->
                    Some
                      (match Json.find "result" msg with
                      | Some r -> message_of_json r
                      | None -> Message.Null)
                | _ -> loop ())))
  in
  loop ()

(* Cancel started durable work left in flight when a run ends or is
   interrupted for real. Never called on suspend. *)
let cancel_started host run =
  (* A durable call admitted just before the program ended may still
     be in start on its thread; wait for it to settle into started
     (or finish) so its work is cancelled, not leaked. *)
  let deadline = Unix.gettimeofday () +. 2. in
  let rec wait_starts () =
    let pending =
      with_run_lock run (fun () ->
          List.exists
            (fun entry ->
              entry.durable
              &&
              match entry.phase with
              | Running_blocking -> true
              | Running_idempotent | Durable_started _ | Settled _ -> false)
            run.journal)
    in
    if pending && Unix.gettimeofday () < deadline then (
      Thread.delay 0.001;
      wait_starts ())
  in
  wait_starts ();
  let started =
    with_run_lock run (fun () ->
        run.detached <- true;
        List.filter_map
          (fun entry ->
            match entry.phase with
            | Durable_started data when not entry.cancel_done ->
                entry.cancel_done <- true;
                Some (entry, data)
            | _ -> None)
          run.journal)
  in
  List.iter
    (fun (entry, data) ->
      if entry.method_name = "agent" then
        match host.agent_durable with
        | Some durable -> (try durable.agent_cancel data with _ -> ())
        | None -> ()
      else
        match tool_kind host entry.name with
        | Durable phases -> (try phases.cancel data with _ -> ())
        | Plain | Idempotent -> ())
    started;
  (* Calls still in flight when the run ends or is interrupted for
     real settle their after hook as interrupted, once. *)
  let in_flight =
    with_run_lock run (fun () ->
        List.filter
          (fun entry ->
            match entry.phase with
            | Settled _ -> false
            | Running_blocking | Running_idempotent | Durable_started _ ->
                true)
          run.journal)
  in
  List.iter (fun entry -> fire_after host entry Interrupted_result) in_flight

let blocking_calls run =
  with_run_lock run (fun () ->
      List.filter_map
        (fun entry ->
          match entry.phase with
          | Running_blocking -> Some (entry.key, entry.display)
          | Running_idempotent | Durable_started _ | Settled _ -> None)
        run.journal)

(* ---------- compile / execute ---------- *)

let diagnostic_of_json value =
  let field name =
    match value with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  {
    kind =
      (match field "kind" with Some (Message.String k) -> k | _ -> "ExecutionFailure");
    message =
      (match field "message" with Some (Message.String m) -> m | _ -> "");
    line = (match field "line" with Some (Message.Int n) -> Some n | _ -> None);
    column =
      (match field "column" with Some (Message.Int n) -> Some n | _ -> None);
    suggestions =
      (match field "suggestions" with
      | Some (Message.Array items) ->
          List.filter_map (function Message.String s -> Some s | _ -> None) items
      | _ -> []);
  }

let compile host code =
  match
    request host ~timeout_ms:30_000 "compile"
      (Message.Object [ ("code", Message.String code) ])
  with
  | Some (Message.Object fields) -> (
      match List.assoc_opt "ok" fields with
      | Some (Message.Bool true) -> Ok ()
      | _ ->
          Error
            (diagnostic_of_json
               (Option.value (List.assoc_opt "error" fields) ~default:Message.Null)))
  | _ -> Error (diagnostic "ExecutionFailure" "Code Mode host did not respond.")

let truncate_output limits value logs =
  match limits.max_output_bytes with
  | None -> (value, logs, false)
  | Some max ->
      let text = Codemode.json_compact value in
      if String.length text <= max then (value, logs, false)
      else
        ( Message.String (Tui_util.utf8_byte_prefix text max),
          logs,
          true )

let uuid_counter = ref 0

let new_run_id () =
  incr uuid_counter;
  let seed =
    int_of_float (Unix.gettimeofday () *. 1000.)
    lxor (Unix.getpid () lsl 16) lxor (!uuid_counter * 2654435761)
  in
  let state = ref seed in
  let next () =
    state := (!state * 1103515245 + 12345) land 0x7fffffff;
    !state
  in
  Printf.sprintf "%04x%04x-%04x-4%03x-%04x-%04x%04x%04x" (next () land 0xffff)
    (next () land 0xffff) (next () land 0xffff) (next () land 0xfff)
    (0x8000 lor (next () land 0x3fff))
    (next () land 0xffff) (next () land 0xffff) (next () land 0xffff)

let seed_of_run_id run_id =
  let hash = ref 2166136261 in
  String.iter
    (fun c -> hash := (!hash lxor Char.code c) * 16777619 land 0xffffffff)
    run_id;
  if !hash = 0 then 1 else !hash

let outcome_of_response host run parsed response ~timeout_ms =
  match response with
  | None ->
      Failure
        {
          error =
            diagnostic "TimeoutExceeded"
              (match timeout_ms with
              | Some t ->
                  Printf.sprintf "Code Mode execution timed out after %dms." t
              | None -> "Code Mode execution timed out.");
          logs = [];
          truncated = false;
          tool_calls = calls_of_run run;
        }
  | Some (Message.Object fields) -> (
      let logs =
        match List.assoc_opt "logs" fields with
        | Some (Message.Array items) ->
            List.filter_map
              (function Message.String s -> Some s | _ -> None)
              items
        | _ -> []
      in
      match List.assoc_opt "ok" fields with
      | Some (Message.Bool true) ->
          let value =
            Option.value (List.assoc_opt "value" fields) ~default:Message.Null
          in
          let value, logs, truncated = truncate_output host.limits value logs in
          Success
            { value; warnings = []; logs; truncated; tool_calls = calls_of_run run }
      | _ ->
          let error =
            diagnostic_of_json
              (Option.value (List.assoc_opt "error" fields)
                 ~default:Message.Null)
          in
          let error =
            let explained =
              Codemode.explain_input_error parsed
                {
                  Codemode.kind = error.kind;
                  message = error.message;
                  line = Option.value error.line ~default:0;
                  column = Option.value error.column ~default:0;
                }
            in
            { error with message = explained.message }
          in
          Failure { error; logs; truncated = false; tool_calls = calls_of_run run })
  | Some _ ->
      Failure
        {
          error = diagnostic "ExecutionFailure" "Code Mode host error.";
          logs = [];
          truncated = false;
          tool_calls = calls_of_run run;
        }

let eval_params ~session_id ~mode ~inputs ?bindings ~seed code =
  Message.Object
    ([
       ("code", Message.String code);
       ("sessionID", Message.String session_id);
       ("inputs", inputs);
       ("repl", Message.Bool mode.Codemode.repl);
       ("agents", Message.Bool mode.Codemode.agents);
       ("full", Message.Bool mode.Codemode.full);
       ("seed", Message.Int seed);
     ]
    @
    match bindings with
    | Some bindings -> [ ("bindings", bindings) ]
    | None -> [])

let inputs_of_parsed parsed =
  match parsed.Codemode.inputs with
  | None -> Message.Object []
  | Some pairs ->
      Message.Object (List.map (fun (k, v) -> (k, Message.String v)) pairs)


(* ---------- OCaml codemode (0.1.13 default) ---------- *)

(* Run an OCaml tool-call program in-process. Same handler,
   catalog, limits and call records as the JS host path; no
   Bun/Node process is spawned. *)
let execute_ocaml host ~session_id parsed =
  let logs = ref [] in
  let calls = ref [] in
  let call_mutex = Mutex.create () in
  let record name status input =
    Mutex.lock call_mutex;
    calls := !calls @ [ { name; status; input = Some input } ];
    Mutex.unlock call_mutex
  in
  let ctx : Codemode_ocaml.context =
    {
      call_tool =
        (fun path input ->
          Mutex.lock call_mutex;
          host.call_count <- host.call_count + 1;
          let count = host.call_count in
          Mutex.unlock call_mutex;
          match host.limits.max_tool_calls with
          | Some max when count > max ->
              record path "error" input;
              Error
                (Printf.sprintf "Tool call limit of %d exceeded." max)
          | _ -> (
              match List.find_opt (fun e -> e.path = path) host.entries with
              | None ->
                  record path "error" input;
                  Error (unknown_tool host.entries path).message
              | Some tool ->
                  let input =
                    if tool.freeform then
                      match input with
                      | Message.String s ->
                          Message.Object [ ("input", Message.String s) ]
                      | other -> other
                    else input
                  in
                  (match host.handler.call_tool path input with
                   | Ok json ->
                       record path "completed" input;
                       Ok json
                   | Error d ->
                       record path "error" input;
                       Error d.message)));
      search = (fun input -> search host.entries input);
      inputs =
        (match parsed.Codemode.inputs with
         | Some pairs -> pairs
         | None -> []);
      session_id;
      log = (fun message -> logs := !logs @ [ message ]);
    }
  in
  host.calls <- [];
  match
    with_collector host.diffs (fun () ->
        Codemode_ocaml.run ctx parsed.Codemode.code)
  with
  | Ok value ->
      let value, logs, truncated =
        truncate_output host.limits value !logs
      in
      host.calls <- !calls;
      Success
        { value; warnings = []; logs; truncated; tool_calls = !calls }
  | Error message ->
      host.calls <- !calls;
      Failure
        {
          error = diagnostic "ExecutionFailure" message;
          logs = !logs;
          truncated = false;
          tool_calls = !calls;
        }

let codemode_language code =
  match Sys.getenv_opt "OPENCODE_CODEMODE" with
  | Some "js" -> `Js
  | Some "ocaml" -> `Ocaml
  | _ -> if Codemode_ocaml.looks_like_ocaml code then `Ocaml else `Js

let execute host ~session_id ?(mode = Codemode.plain_mode) ?bindings ?diffs code =
  (match diffs with Some collector -> host.diffs <- collector | None -> ());
  host.diffs.diff_calls <-
    Some
      (fun () ->
        match host.current_run with
        | Some run -> calls_of_run run
        | None -> host.calls);
  host.calls <- [];
  host.call_count <- 0;
  match Codemode.parse_input_blocks code with
  | Error e ->
      Failure
        {
          error = diagnostic ~line:e.line ~column:e.column e.kind e.message;
          logs = [];
          truncated = false;
          tool_calls = [];
        }
  | Ok parsed when codemode_language parsed.Codemode.code = `Ocaml ->
      execute_ocaml host ~session_id parsed
  | Ok parsed ->
      let run_id = new_run_id () in
      let run = make_run_state ~run_id () in
      host.current_run <- Some run;
      host.seed <- seed_of_run_id run_id;
      let timeout_ms =
        match host.limits.timeout_ms with Some t -> t + 5_000 | None -> 600_000
      in
      let response =
        with_collector host.diffs (fun () ->
            request host ~timeout_ms "eval"
              (eval_params ~session_id ~mode
                 ~inputs:(inputs_of_parsed parsed) ?bindings ~seed:host.seed
                 parsed.code))
      in
      (* Unfinished work is interrupted when the program ends; started
         durable work is cancelled. *)
      cancel_started host run;
      host.current_run <- None;
      host.calls <- calls_of_run run;
      (match response with
      | None ->
          (* A busy loop outlived the timeout: replace the host so the
             runtime stays usable (repl sessions in it are lost). *)
          kill_host host;
          respawn_host host
      | Some _ -> ());
      outcome_of_response host run parsed response
        ~timeout_ms:host.limits.timeout_ms

(* ---------- program / suspend / resume ---------- *)

type suspended_state = {
  build : string;
  run_id : string;
  session_id : string;
  code : string;
  source_hash : string;
  bindings : Message.json option;
  mode : Codemode.mode;
  extensions : string list;
  limits : limits;
  active_ms : int;
  admitted : int;
  seed : int;
  journal : journal_entry list;
  (* Snapshot-hook encodings of extension results, by journal seq. *)
  host_values : (string * int * Message.json) list;
  hooked_names : string list;
  (* diffs.ts State carried across suspend/resume. *)
  diffs : diff_entry list * int;
}

type program_outcome =
  | Completed of outcome
  | Suspended of suspended_state
  | Interrupted

type program_status =
  | Not_started
  | Running of host * run_state * float
  | Ended of (program_outcome, snapshot_error) result

type program = {
  entries : tool_entry list;
  handler : handler;
  api : api_fn option;
  mode : Codemode.mode;
  session_id : string;
  code : string;
  bindings : Message.json option;
  run_id : string;
  limits : limits;
  seed : int;
  kinds : (string, call_kind) Hashtbl.t;
  hooks : hooks;
  snapshot_hooks : (string, snapshot_hook) Hashtbl.t;
  agent_durable : agent_durable option;
  diffs : diff_collector;
  resume_state : suspended_state option;
  mutex : Mutex.t;
  cond : Condition.t;
  mutable status : program_status;
  mutable interrupt_requested : bool;
}

let make_program ~entries ~handler ?api ?(mode = Codemode.plain_mode)
    ?(session_id = "") ?run_id ?(limits = no_limits) ?bindings
    ?(hooks = no_hooks) ?(snapshot_hooks = []) ?agent_durable
    ?(diffs = make_diff_collector ()) code =
  validate_limits limits;
  let run_id = Option.value run_id ~default:(new_run_id ()) in
  {
    entries;
    handler;
    api;
    mode;
    session_id;
    code;
    bindings;
    run_id;
    limits;
    seed = seed_of_run_id run_id;
    kinds = Hashtbl.create 8;
    hooks;
    snapshot_hooks =
      (let table = Hashtbl.create 4 in
       List.iter (fun (name, hook) -> Hashtbl.replace table name hook)
         snapshot_hooks;
       table);
    agent_durable;
    diffs;
    resume_state = None;
    mutex = Mutex.create ();
    cond = Condition.create ();
    status = Not_started;
    interrupt_requested = false;
  }

let set_program_tool_kind program path kind =
  Hashtbl.replace program.kinds path kind

let program_tool_kind program path =
  match Hashtbl.find_opt program.kinds path with
  | Some kind -> kind
  | None -> default_tool_kind path

let resume_program ~entries ~handler ?api ?mode ?(hooks = no_hooks)
    ?(snapshot_hooks = []) ?agent_durable (state : suspended_state) =
  {
    entries;
    handler;
    api;
    mode = Option.value mode ~default:state.mode;
    session_id = state.session_id;
    code = state.code;
    bindings = state.bindings;
    run_id = state.run_id;
    limits = state.limits;
    seed = state.seed;
    kinds = Hashtbl.create 8;
    hooks;
    snapshot_hooks =
      (let table = Hashtbl.create 4 in
       List.iter (fun (name, hook) -> Hashtbl.replace table name hook)
         snapshot_hooks;
       table);
    agent_durable;
    diffs = restore_diff_collector state.diffs;
    resume_state = Some state;
    mutex = Mutex.create ();
    cond = Condition.create ();
    status = Not_started;
    interrupt_requested = false;
  }

let source_hash code = Digest.to_hex (Digest.string code)

let validate_resume program (state : suspended_state) =
  if state.build <> snapshot_build then
    Error
      {
        message =
          Printf.sprintf
            "The state was saved by another psychoscript build (%s)."
            state.build;
      }
  else if
    List.sort compare (Codemode.run_extensions program.mode)
    <> List.sort compare state.extensions
  then
    Error
      { message = "The state was saved by a runtime with other host globals." }
  else if state.source_hash <> source_hash state.code then
    Error { message = "Source main does not match its hash." }
  else
    let durable_gone =
      List.exists
        (fun entry ->
          match entry.phase with
          | Durable_started _ ->
              if entry.method_name = "agent" then
                program.agent_durable = None
              else (
                match program_tool_kind program entry.name with
                | Durable _ ->
                    not
                      (List.exists
                         (fun e -> e.path = entry.name)
                         program.entries)
                | Plain | Idempotent -> true)
          | Running_blocking | Running_idempotent | Settled _ -> false)
        state.journal
    in
    if durable_gone then
      Error
        {
          message =
            "The state cannot resume because that function is no longer a \
             durable function.";
        }
    else if
      List.exists
        (fun name -> not (Hashtbl.mem program.snapshot_hooks name))
        state.hooked_names
    then
      Error
        {
          message =
            "This state was saved by a runtime with other host globals; \
             resume it with the same ones.";
        }
    else Ok ()

let finish_program program result =
  Mutex.lock program.mutex;
  (match program.status with
  | Ended _ -> ()
  | Not_started | Running _ ->
      program.status <- Ended result;
      Condition.broadcast program.cond);
  let final =
    match program.status with Ended result -> result | _ -> result
  in
  Mutex.unlock program.mutex;
  final

let rec run_program program =
  Mutex.lock program.mutex;
  let already =
    match program.status with
    | Not_started -> None
    | Running _ | Ended _ -> Some ()
  in
  Mutex.unlock program.mutex;
  if already <> None then
    invalid_arg "A program runs once; make another with program or resume.";
  match program.resume_state with
  | Some state -> (
      match validate_resume program state with
      | Error e -> finish_program program (Error e)
      | Ok () -> run_program_started program (Some state))
  | None -> run_program_started program None

and run_program_started program state =
  match Codemode.parse_input_blocks program.code with
  | Error e ->
      finish_program program
        (Ok
           (Completed
              (Failure
                 {
                   error =
                     diagnostic ~line:e.line ~column:e.column e.kind e.message;
                   logs = [];
                   truncated = false;
                   tool_calls = [];
                 })))
  | Ok parsed ->
      let limits =
        match state with Some state -> state.limits | None -> program.limits
      in
      let host =
        spawn ~entries:program.entries ~handler:program.handler ~limits
          ?api:program.api ()
      in
      Hashtbl.iter (set_tool_kind host) program.kinds;
      host.hooks <- program.hooks;
      Hashtbl.iter (set_snapshot_hook host) program.snapshot_hooks;
      host.agent_durable <- program.agent_durable;
      host.diffs <- program.diffs;
      program.diffs.diff_calls <-
        Some
          (fun () ->
            match host.current_run with
            | Some run -> calls_of_run run
            | None -> host.calls);
      (* Snapshot hooks decode each saved host value once, restoring
         the journaled result the resumed program replays. *)
      (match state with
      | Some state ->
          List.iter
            (fun (name, seq, data) ->
              match Hashtbl.find_opt program.snapshot_hooks name with
              | Some hook -> (
                  match hook.decode data with
                  | Ok value ->
                      List.iter
                        (fun entry ->
                          if entry.seq = seq then
                            match entry.phase with
                            | Settled (Ok _) ->
                                entry.phase <- Settled (Ok value)
                            | _ -> ())
                        state.journal
                  | Error _ -> ())
              | None -> ())
            state.host_values
      | None -> ());
      let journal, admitted, active_ms =
        match state with
        | Some state -> (state.journal, state.admitted, state.active_ms)
        | None -> ([], 0, 0)
      in
      let run = make_run_state ~run_id:program.run_id ~admitted ~journal () in
      host.current_run <- Some run;
      host.seed <- program.seed;
      Mutex.lock program.mutex;
      program.status <- Running (host, run, Unix.gettimeofday ());
      Condition.broadcast program.cond;
      let interrupted = program.interrupt_requested in
      Mutex.unlock program.mutex;
      if interrupted then (
        cancel_started host run;
        kill_host host;
        shutdown host;
        finish_program program (Ok Interrupted))
      else
        let remaining_ms =
          match limits.timeout_ms with
          | Some t -> max 1 (t - active_ms)
          | None -> 600_000
        in
        let response =
          with_collector program.diffs (fun () ->
              request host ~timeout_ms:remaining_ms "eval"
                (eval_params ~session_id:program.session_id
                   ~mode:program.mode ~inputs:(inputs_of_parsed parsed)
                   ?bindings:program.bindings ~seed:program.seed parsed.code))
        in
        Mutex.lock program.mutex;
        let status = program.status in
        let interrupted = program.interrupt_requested in
        Mutex.unlock program.mutex;
        (match status with
        | Ended result ->
            (* Suspended from another thread: run() returns the same
               Suspended. *)
            shutdown host;
            result
        | Not_started | Running _ ->
            if interrupted then (
              shutdown host;
              finish_program program (Ok Interrupted))
            else (
              cancel_started host run;
              host.current_run <- None;
              shutdown host;
              finish_program program
                (Ok
                   (Completed
                      (outcome_of_response host run parsed response
                         ~timeout_ms:limits.timeout_ms)))))

let extension_global_of entry =
  match entry.method_name with
  | "fetch_begin" -> Some "fetch"
  | "agent" -> Some "agent"
  | "llm" -> Some "llm"
  | "agent_start" -> Some "agent.start"
  | _ -> None

(* Encode every settled extension result whose global has snapshot
   hooks, once per value. Encode failure fails the suspend and the
   run continues, with the original wording. *)
let encode_host_values (host : host) (run : run_state) =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | entry :: rest -> (
        match (extension_global_of entry, entry.phase) with
        | Some name, Settled (Ok value) -> (
            match Hashtbl.find_opt host.snapshot_hooks name with
            | None -> go acc rest
            | Some hook -> (
                match hook.encode value with
                | Ok data -> go ((name, entry.seq, data) :: acc) rest
                | Error (Encode_threw message) ->
                    Error
                      (Printf.sprintf
                         "The run's state couldn't be saved: The host \
                          function %s couldn't save a value it returned: %s"
                         name message)
                | Error (Encode_non_plain kind) ->
                    Error
                      (Printf.sprintf
                         "The run's state couldn't be saved: The host \
                          function %s saved a value it returned as data \
                          holding %s; snapshot.encode must give plain data \
                          (JSON values and Uint8Arrays)."
                         name kind)))
        | _ -> go acc rest)
  in
  go [] run.journal

let state_of_run (program : program) (host : host) (run : run_state) started
    host_values =
  let active_ms =
    (match program.resume_state with
    | Some state -> state.active_ms
    | None -> 0)
    + int_of_float ((Unix.gettimeofday () -. started) *. 1000.)
  in
  {
    build = snapshot_build;
    run_id = program.run_id;
    session_id = program.session_id;
    code = program.code;
    source_hash = source_hash program.code;
    bindings = program.bindings;
    mode = program.mode;
    extensions = Codemode.run_extensions program.mode;
    limits = host.limits;
    active_ms;
    admitted = run.admitted;
    seed = program.seed;
    journal = run.journal;
    host_values;
    hooked_names =
      List.sort_uniq compare (List.map (fun (name, _, _) -> name) host_values);
    diffs = diff_state program.diffs;
  }

let rec suspend_program ?max_bytes program =
  Mutex.lock program.mutex;
  match program.status with
  | Ended (Ok outcome) ->
      Mutex.unlock program.mutex;
      Ok outcome
  | Ended (Error e) ->
      Mutex.unlock program.mutex;
      Error { message = e.message; running = [] }
  | Not_started ->
      (* Before run() starts, suspend waits for it to start. *)
      Condition.wait program.cond program.mutex;
      Mutex.unlock program.mutex;
      suspend_program ?max_bytes program
  | Running (host, run, started) ->
      Mutex.unlock program.mutex;
      (* Detach under the run lock so no new call is admitted into
         the saved state after the blocker check. *)
      let blocked_or_state =
        with_run_lock run (fun () ->
            let blockers =
              List.filter_map
                (fun entry ->
                  match entry.phase with
                  | Running_blocking -> Some (entry.key, entry.display)
                  | Running_idempotent | Durable_started _ | Settled _ ->
                      None)
                run.journal
            in
            if blockers <> [] then Error blockers
            else
              match encode_host_values host run with
              | Error message -> Error [ ("", message) ]
              | Ok host_values ->
                  run.detached <- true;
                  Ok (state_of_run program host run started host_values))
      in
      (match blocked_or_state with
      | Error [ ("", message) ] -> Error { message; running = [] }
      | Error running ->
          Error
            {
              message =
                Printf.sprintf "The run can't be suspended while %s is running."
                  (String.concat ", " (List.map snd running));
              running;
            }
      | Ok state -> (
          let bytes = state_to_bytes state in
          match max_bytes with
          | Some max when String.length bytes > max ->
              (* Too large: the suspend fails and the run goes on. *)
              with_run_lock run (fun () -> run.detached <- false);
              Error
                {
                  message =
                    Printf.sprintf
                      "Code mode snapshot is %d bytes, over the %d byte limit"
                      (String.length bytes) max;
                  running = [];
                }
          | _ ->
              let result =
                finish_program program (Ok (Suspended state))
              in
              kill_host host;
              (match result with
              | Ok outcome -> Ok outcome
              | Error e -> Error { message = e.message; running = [] })))

and state_to_bytes state = Codemode.json_compact (state_to_json state)

and state_to_json state =
  let opt_int = function
    | Some n -> Message.Int n
    | None -> Message.Null
  in
  let diagnostic_json d =
    Message.Object
      [
        ("kind", Message.String d.kind);
        ("message", Message.String d.message);
        ( "suggestions",
          Message.Array (List.map (fun s -> Message.String s) d.suggestions) );
      ]
  in
  let entry_json entry =
    let status, extra =
      match entry.phase with
      | Settled (Ok value) -> ("completed", [ ("result", value) ])
      | Settled (Error d) -> ("completed", [ ("error", diagnostic_json d) ])
      | Running_idempotent -> ("queued", [])
      | Durable_started data -> ("started", [ ("data", data) ])
      | Running_blocking -> ("queued", [])
    in
    Message.Object
      ([
         ("seq", Message.Int entry.seq);
         ("key", Message.String entry.key);
         ("display", Message.String entry.display);
         ("name", Message.String entry.name);
         ("method", Message.String entry.method_name);
         ("input", entry.input);
         ("counted", Message.Bool entry.counted);
         ("status", Message.String status);
         ("after", Message.Bool entry.after_done);
       ]
      @ extra)
  in
  Message.Object
    [
      ( "header",
        Message.Object
          [
            ("build", Message.String state.build);
            ("fingerprint", Message.String run_state_format);
            ("runId", Message.String state.run_id);
            ("sessionID", Message.String state.session_id);
            ( "limits",
              Message.Object
                [
                  ("timeoutMs", opt_int state.limits.timeout_ms);
                  ("maxOutputBytes", opt_int state.limits.max_output_bytes);
                  ("maxValueDepth", Message.Int 256);
                ] );
            ( "metadata",
              Message.Object
                [
                  ("maxToolCalls", opt_int state.limits.max_tool_calls);
                  ( "calls",
                    Message.Array
                      (List.filter_map
                         (fun entry ->
                           if entry.counted then
                             Some
                               (Message.Object
                                  [ ("name", Message.String entry.name) ])
                           else None)
                         state.journal) );
                  ( "before",
                    Message.Array
                      (List.filter_map
                         (fun entry ->
                           if entry.before_done then
                             Some (Message.String entry.key)
                           else None)
                         state.journal) );
                ] );
            ( "budget",
              Message.Object [ ("activeMs", Message.Int state.active_ms) ] );
            ( "sources",
              Message.Array
                [
                  Message.Object
                    [
                      ("name", Message.String "main");
                      ("code", Message.String state.code);
                      ("hash", Message.String state.source_hash);
                    ];
                ] );
            ( "extensions",
              Message.Array
                (List.map (fun name -> Message.String name) state.extensions) );
            ( "snapshotHooks",
              Message.Array
                (List.map (fun name -> Message.String name) state.hooked_names)
            );
          ] );
      ( "hostValues",
        Message.Array
          (List.map
             (fun (name, seq, data) ->
               Message.Object
                 [
                   ("name", Message.String name);
                   ("seq", Message.Int seq);
                   ("data", data);
                 ])
             state.host_values) );
      ("bindings", Option.value state.bindings ~default:Message.Null);
      ( "mode",
        Message.Object
          [
            ("full", Message.Bool state.mode.Codemode.full);
            ("agents", Message.Bool state.mode.Codemode.agents);
            ("repl", Message.Bool state.mode.Codemode.repl);
            ("subagent", Message.Bool state.mode.Codemode.subagent);
          ] );
      ( "diffs",
        Message.Object
          [
            ( "files",
              Message.Array (List.map diff_entry_json (fst state.diffs)) );
            ("budget", Message.Int (snd state.diffs));
          ] );
      ("admitted", Message.Int state.admitted);
      ("seed", Message.Int state.seed);
      ("journal", Message.Array (List.map entry_json state.journal));
    ]

let state_of_json json =
  let field name = field_of json name in
  let header = Option.value (field "header") ~default:Message.Null in
  let hfield name = field_of header name in
  let int_opt = function Some (Message.Int n) -> Some n | _ -> None in
  let limits_json = Option.value (hfield "limits") ~default:Message.Null in
  let metadata = Option.value (hfield "metadata") ~default:Message.Null in
  let budget = Option.value (hfield "budget") ~default:Message.Null in
  let source =
    match hfield "sources" with
    | Some (Message.Array (first :: _)) -> first
    | _ -> Message.Null
  in
  let mode_json = Option.value (field "mode") ~default:Message.Null in
  let bool_field json name =
    match field_of json name with Some (Message.Bool b) -> b | _ -> false
  in
  let before_keys =
    match field_of metadata "before" with
    | Some (Message.Array items) ->
        List.filter_map (function Message.String k -> Some k | _ -> None) items
    | _ -> []
  in
  let journal =
    match field "journal" with
    | Some (Message.Array items) ->
        List.map
          (fun item ->
            let phase =
              match string_field item "status" with
              | "completed" -> (
                  match field_of item "error" with
                  | Some error ->
                      Settled
                        (Error
                           {
                             kind = string_field error "kind";
                             message = string_field error "message";
                             line = None;
                             column = None;
                             suggestions =
                               (match field_of error "suggestions" with
                               | Some (Message.Array items) ->
                                   List.filter_map
                                     (function
                                       | Message.String s -> Some s
                                       | _ -> None)
                                     items
                               | _ -> []);
                           })
                  | None ->
                      Settled
                        (Ok
                           (Option.value (field_of item "result")
                              ~default:Message.Null)))
              | "started" ->
                  Durable_started
                    (Option.value (field_of item "data") ~default:Message.Null)
              | _ -> Running_idempotent
            in
            {
              seq =
                (match field_of item "seq" with
                | Some (Message.Int n) -> n
                | _ -> 0);
              key = string_field item "key";
              display = string_field item "display";
              name = string_field item "name";
              method_name = string_field item "method";
              input =
                Option.value (field_of item "input") ~default:Message.Null;
              counted = bool_field item "counted";
              durable = string_field item "status" = "started";
              phase;
              cancel_done = false;
              before_done = List.mem (string_field item "key") before_keys;
              after_done = bool_field item "after";
            })
          items
    | _ -> []
  in
  {
    build = string_field header "build";
    run_id = string_field header "runId";
    session_id = string_field header "sessionID";
    code = string_field source "code";
    source_hash = string_field source "hash";
    bindings =
      (match field "bindings" with
      | Some Message.Null | None -> None
      | Some bindings -> Some bindings);
    mode =
      {
        Codemode.full = bool_field mode_json "full";
        agents = bool_field mode_json "agents";
        repl = bool_field mode_json "repl";
        subagent = bool_field mode_json "subagent";
      };
    extensions =
      (match hfield "extensions" with
      | Some (Message.Array items) ->
          List.filter_map
            (function Message.String s -> Some s | _ -> None)
            items
      | _ -> []);
    limits =
      {
        timeout_ms = int_opt (field_of limits_json "timeoutMs");
        max_tool_calls = int_opt (field_of metadata "maxToolCalls");
        max_output_bytes = int_opt (field_of limits_json "maxOutputBytes");
      };
    active_ms =
      (match field_of budget "activeMs" with
      | Some (Message.Int n) -> n
      | _ -> 0);
    admitted =
      (match field "admitted" with Some (Message.Int n) -> n | _ -> 0);
    seed =
      (match field "seed" with Some (Message.Int n) -> n | _ -> 1);
    journal;
    host_values =
      (match field "hostValues" with
      | Some (Message.Array items) ->
          List.map
            (fun item ->
              ( string_field item "name",
                (match field_of item "seq" with
                | Some (Message.Int n) -> n
                | _ -> 0),
                Option.value (field_of item "data") ~default:Message.Null ))
            items
      | _ -> []);
    diffs =
      (let diffs_json = Option.value (field "diffs") ~default:Message.Null in
       let entries =
         match field_of diffs_json "files" with
         | Some (Message.Array items) ->
             List.filter_map
               (fun item ->
                 match field_of item "file" with
                 | Some (Message.String file) ->
                     let int_field name =
                       match field_of item name with
                       | Some (Message.Int n) -> Some n
                       | _ -> None
                     in
                     Some
                       {
                         file;
                         status =
                           (match field_of item "status" with
                            | Some (Message.String status) -> status
                            | _ -> "modified");
                         additions = int_field "additions";
                         deletions = int_field "deletions";
                         patch =
                           (match field_of item "patch" with
                            | Some (Message.String patch) -> Some patch
                            | _ -> None);
                       }
                 | _ -> None)
               items
         | _ -> []
       in
       let budget =
         match field_of diffs_json "budget" with
         | Some (Message.Int n) -> n
         | _ -> diff_max_patch_bytes
       in
       (entries, budget));
    hooked_names =
      (match hfield "snapshotHooks" with
      | Some (Message.Array items) ->
          List.filter_map
            (function Message.String name -> Some name | _ -> None)
            items
      | _ -> []);
  }

let state_of_bytes bytes =
  match Json.parse bytes with
  | Error e -> Error { message = "Invalid snapshot: " ^ e.Json.message }
  | Ok json -> (
      let state = state_of_json (message_of_json json) in
      if state.run_id = "" || state.build = "" then
        Error { message = "Invalid snapshot: missing header." }
      else Ok state)

let interrupt_program program =
  Mutex.lock program.mutex;
  program.interrupt_requested <- true;
  let running =
    match program.status with
    | Running (host, run, _) -> Some (host, run)
    | Not_started | Ended _ -> None
  in
  Mutex.unlock program.mutex;
  match running with
  | Some (host, run) ->
      cancel_started host run;
      kill_host host
  | None -> ()

(* execute() over a program: a suspended outcome is the original's
   ExecutionFailure diagnostic, with the admitted tool calls. *)
let outcome_of_program = function
  | Completed outcome -> outcome
  | Interrupted ->
      Failure
        {
          error = diagnostic "ExecutionFailure" "interrupted";
          logs = [];
          truncated = false;
          tool_calls = [];
        }
  | Suspended state ->
      Failure
        {
          error =
            diagnostic "ExecutionFailure"
              "The program suspended, which isn't supported here.";
          logs = [];
          truncated = false;
          tool_calls =
            List.filter_map
              (fun entry ->
                if entry.counted then
                  Some
                    {
                      name = entry.name;
                      status = "running";
                      input = Some entry.input;
                    }
                else None)
              state.journal;
        }

(* ---------- repl snapshot / restore ---------- *)

type snapshot = {
  session_id : string;
  bindings : Message.json;
  (* Unloaded cold bindings by SHA-256 hash (base64 of the encoded
     binding JSON); bindings reference them as {$blob: hash}. *)
  blobs : Message.json;
}

type binding_info = { binding_name : string; binding_kind : string; binding_bytes : int }

let snapshot host ~session_id =
  let bindings =
    match
      request host ~timeout_ms:30_000 "snapshot"
        (Message.Object [ ("sessionID", Message.String session_id) ])
    with
    | Some (Message.Object fields) ->
        Option.value (List.assoc_opt "bindings" fields)
          ~default:(Message.Object [])
    | _ -> Message.Object []
  in
  let blobs =
    match request host ~timeout_ms:30_000 "blobs" (Message.Object []) with
    | Some (Message.Object fields) ->
        Option.value (List.assoc_opt "blobs" fields)
          ~default:(Message.Object [])
    | _ -> Message.Object []
  in
  { session_id; bindings; blobs }

let snapshot_to_json snap =
  Message.Object
    ([
       ("sessionID", Message.String snap.session_id);
       ("bindings", snap.bindings);
     ]
    @
    match snap.blobs with
    | Message.Object (_ :: _) -> [ ("blobs", snap.blobs) ]
    | _ -> [])

let snapshot_of_json = function
  | Message.Object fields ->
      {
        session_id =
          (match List.assoc_opt "sessionID" fields with
          | Some (Message.String s) -> s
          | _ -> "");
        bindings =
          Option.value (List.assoc_opt "bindings" fields)
            ~default:(Message.Object []);
        blobs =
          Option.value (List.assoc_opt "blobs" fields)
            ~default:(Message.Object []);
      }
  | _ ->
      { session_id = ""; bindings = Message.Object []; blobs = Message.Object [] }

(* session.save: the snapshot, or a SuspendError when over maxBytes. *)
let session_save host ~session_id ?max_bytes () =
  let snap = snapshot host ~session_id in
  let bytes = Codemode.json_compact (snapshot_to_json snap) in
  match max_bytes with
  | Some max when String.length bytes > max ->
      Error
        {
          message =
            Printf.sprintf
              "Code mode snapshot is %d bytes, over the %d byte limit"
              (String.length bytes) max;
          running = [];
        }
  | _ -> Ok snap

let restore host ?(mode = Codemode.plain_mode) snap =
  ignore
    (request host ~timeout_ms:30_000 "restore"
       (Message.Object
          [
            ("sessionID", Message.String snap.session_id);
            ("bindings", snap.bindings);
            ("blobs", snap.blobs);
            ("agents", Message.Bool mode.agents);
            ("full", Message.Bool mode.full);
            ("seed", Message.Int host.seed);
          ]))

let bindings host ~session_id =
  match
    request host ~timeout_ms:30_000 "bindings"
      (Message.Object [ ("sessionID", Message.String session_id) ])
  with
  | Some (Message.Object fields) -> (
      match List.assoc_opt "names" fields with
      | Some (Message.Array items) ->
          List.filter_map (function Message.String s -> Some s | _ -> None) items
      | _ -> [])
  | _ -> []

let session_bindings_info host ~session_id =
  match
    request host ~timeout_ms:30_000 "bindings"
      (Message.Object [ ("sessionID", Message.String session_id) ])
  with
  | Some (Message.Object fields) -> (
      match List.assoc_opt "info" fields with
      | Some (Message.Array items) ->
          List.map
            (fun item ->
              {
                binding_name = string_field item "name";
                binding_kind = string_field item "kind";
                binding_bytes =
                  (match field_of item "bytes" with
                  | Some (Message.Int n) -> n
                  | _ -> 0);
              })
            items
      | _ -> [])
  | _ -> []

type trim_group = { trim_name : string; trim_bytes : int }

type trim_result = {
  unloaded : trim_group list;
  skipped : trim_group list;
  reloads : int;
}

(* session.trim (repl.ts unloadCold): unload cold bindings big
   enough to be worth a blob, or every unloadable binding with
   [all]. Unloaded bindings fault back in on first read; a missing
   or corrupt blob fails that read with the lost-blob wording. *)
let session_trim host ~session_id ?(all = false) () =
  match
    request host ~timeout_ms:30_000 "trim"
      (Message.Object
         [ ("sessionID", Message.String session_id); ("all", Message.Bool all) ])
  with
  | Some (Message.Object fields) ->
      let groups name =
        match List.assoc_opt name fields with
        | Some (Message.Array items) ->
            List.map
              (fun item ->
                {
                  trim_name = string_field item "name";
                  trim_bytes =
                    (match field_of item "bytes" with
                    | Some (Message.Int n) -> n
                    | _ -> 0);
                })
              items
        | _ -> []
      in
      {
        unloaded = groups "unloaded";
        skipped = groups "skipped";
        reloads =
          (match List.assoc_opt "reloads" fields with
          | Some (Message.Int n) -> n
          | _ -> 0);
      }
  | _ -> { unloaded = []; skipped = []; reloads = 0 }

let drop_session host ~session_id =
  ignore
    (request host ~timeout_ms:30_000 "drop"
       (Message.Object [ ("sessionID", Message.String session_id) ]))

(* ---------- handoff signal + snapshot store ----------

   codemode/handoff-signal.ts + snapshot-file.ts: while a server
   handoff is in flight no new full script starts (REFUSED), and
   running full programs suspend once, their state written under
   <cache>/codemode/<runID>.snapshot (MAGIC + version + header
   length + header JSON + state bytes) for the next server's wait
   to resume. *)

let handoff_signal = Handoff_signal.make ()
let handoff_active () = Handoff_signal.active handoff_signal
let clear_handoff () = Handoff_signal.clear handoff_signal

let snapshot_magic = "OPENCODE_CODEMODE_SNAPSHOT"
let snapshot_version = 1

let snapshot_directory () =
  Filename.concat (Global_paths.current ()).Global_paths.cache "codemode"

let safe_run_id run_id =
  run_id <> "" && run_id <> "." && run_id <> ".."
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z')
         || (c >= 'A' && c <= 'Z')
         || (c >= '0' && c <= '9')
         || c = '-' || c = '_' || c = '.')
       run_id

let snapshot_file run_id =
  Filename.concat (snapshot_directory ()) (run_id ^ ".snapshot")

let write_snapshot (state : suspended_state) =
  if not (safe_run_id state.run_id) then
    Error
      (Printf.sprintf "Could not save Code Mode snapshot %S" state.run_id)
  else
    let bytes = state_to_bytes state in
    let header =
      Json.to_string
        (Json.Object
           [
             ("fingerprint", Json.String run_state_format);
             ("runID", Json.String state.run_id);
             ("sessionID", Json.String state.session_id);
             ("state", Json.Object []);
           ])
    in
    let size =
      String.length snapshot_magic + 1 + 4 + String.length header
      + String.length bytes
    in
    if size > snapshot_max_bytes then
      Error
        (Printf.sprintf
           "Code mode snapshot is %d bytes, over the %d byte limit" size
           snapshot_max_bytes)
    else
      try
        let directory = snapshot_directory () in
        (try Unix.mkdir (Filename.dirname directory) 0o700
         with Unix.Unix_error _ -> ());
        (try Unix.mkdir directory 0o700 with Unix.Unix_error _ -> ());
        (try Unix.chmod directory 0o700 with Unix.Unix_error _ -> ());
        let temporary =
          Filename.concat directory
            (Printf.sprintf "%s.%d.tmp" state.run_id (Unix.getpid ()))
        in
        let oc = open_out_bin temporary in
        output_string oc snapshot_magic;
        output_char oc (Char.chr snapshot_version);
        let length = String.length header in
        List.iter
          (fun shift ->
            output_char oc (Char.chr ((length lsr shift) land 0xff)))
          [ 0; 8; 16; 24 ];
        output_string oc header;
        output_string oc bytes;
        close_out oc;
        Unix.rename temporary (snapshot_file state.run_id);
        Ok ()
      with exn ->
        Error
          (Printf.sprintf "Could not save Code Mode snapshot %S: %s"
             state.run_id (Printexc.to_string exn))

let read_snapshot run_id =
  if not (safe_run_id run_id) then None
  else
    let file = snapshot_file run_id in
    try
      let ic = open_in_bin file in
      let contents = really_input_string ic (in_channel_length ic) in
      close_in ic;
      let magic_length = String.length snapshot_magic in
      if
        String.length contents < magic_length + 5
        || String.sub contents 0 magic_length <> snapshot_magic
        || Char.code contents.[magic_length] <> snapshot_version
      then (
        (try Sys.remove file with Sys_error _ -> ());
        None)
      else
        let header_length =
          List.fold_left
            (fun acc shift ->
              acc
              lor (Char.code contents.[magic_length + 1 + shift / 8]
                   lsl shift))
            0 [ 0; 8; 16; 24 ]
        in
        let header_start = magic_length + 5 in
        if header_start + header_length > String.length contents then (
          (try Sys.remove file with Sys_error _ -> ());
          None)
        else
          let bytes =
            String.sub contents (header_start + header_length)
              (String.length contents - header_start - header_length)
          in
          match state_of_bytes bytes with
          | Ok state when state.run_id = run_id -> Some state
          | _ ->
              (try Sys.remove file with Sys_error _ -> ());
              None
    with _ -> None

let remove_snapshot run_id =
  if safe_run_id run_id then
    try Sys.remove (snapshot_file run_id) with Sys_error _ -> ()

(* Running full-mode programs by job id, so a handoff can suspend
   each once (tool.ts save pass). *)
let running_programs : (string, program) Hashtbl.t = Hashtbl.create 8
let running_programs_mutex = Mutex.create ()

let register_running_program id program =
  Mutex.lock running_programs_mutex;
  Hashtbl.replace running_programs id program;
  Mutex.unlock running_programs_mutex

let unregister_running_program id =
  Mutex.lock running_programs_mutex;
  Hashtbl.remove running_programs id;
  Mutex.unlock running_programs_mutex

(* persistent-pty-handoff.ts begin: signal first, then one suspend
   attempt per running full program; a suspended run's snapshot is
   written for the next server. Returns how many runs were saved. *)
let begin_handoff () =
  Handoff_signal.begin_ handoff_signal;
  Mutex.lock running_programs_mutex;
  let programs =
    Hashtbl.fold (fun id program acc -> (id, program) :: acc)
      running_programs []
  in
  Mutex.unlock running_programs_mutex;
  List.fold_left
    (fun saved (_id, program) ->
      match suspend_program program with
      | Ok (Suspended state) -> (
          match write_snapshot state with
          | Ok () -> saved + 1
          | Error _ -> saved)
      | Ok (Completed _ | Interrupted) | Error _ -> saved)
    0 programs

(* ---------- jobs (job.ts) ----------

   A background script runs on its own host subprocess in a thread,
   so the call returns at once and the session keeps working; the
   outcome is collected with wait_job or delivered as the notice. *)

type job = {
  id : string;
  session_id : string;
  started_at : float;
  mutable status : string; (* running | completed | error *)
  mutable outcome : outcome option;
  (* Set when the result was already returned inline (the blocked
     call collected it), so no notice is delivered for it. *)
  mutable claimed : bool;
  mutable completed_at : float option;
  (* cancel tool: quiet cancellation, no notice is delivered. *)
  mutable cancelled : bool;
  (* Per-job diff collector (diffs.ts): this job's files only. *)
  diffs : diff_collector;
}

type job_info = { id : string; session_id : string; started_at : float }

(* Settled-job notice delivery (job.ts deliver): the session layer
   registers a handler that admits the synthetic notice and resumes
   the session. Called once per job that was not claimed inline. *)
let notice_handler :
    (session_id:string -> job_id:string -> status:string ->
     output:string option -> error:string option -> unit)
    option
    ref =
  ref None

let set_notice_handler handler = notice_handler := Some handler

let jobs : (string, job) Hashtbl.t = Hashtbl.create 16
let jobs_mutex = Mutex.create ()

let backgrounded id =
  Printf.sprintf
    "Script %s is still running; its result will arrive in this session." id

(* notice(): the background-result message for a settled job *)
let notice ~id ~status ?output ?error () =
  let state = if status = "running" then "cancelled" else status in
  let body =
    if status = "running" then "Interrupted by server restart."
    else
      match (output, error) with
      | Some output, _ -> output
      | None, Some error -> error
      | None, None -> state
  in
  ( "Script",
    Printf.sprintf
      "<background-result kind=\"codemode\" id=\"%s\" state=\"%s\">\n%s\n</background-result>"
      id state body,
    Message.Object
      [
        ("source", Message.String "codemode");
        ("jobID", Message.String id);
        ("state", Message.String state);
      ] )

let notice_id run_id =
  let stripped =
    if starts_with run_id "cmr_" then
      String.sub run_id 4 (String.length run_id - 4)
    else if starts_with run_id "cm_" then
      String.sub run_id 3 (String.length run_id - 3)
    else run_id
  in
  "msg_" ^ stripped

let block_timeout_ms = 120_000

let waited_text timeout_ms =
  match timeout_ms with
  | None -> "2 minutes"
  | Some timeout when timeout mod 60_000 = 0 ->
      Printf.sprintf "%d minute%s" (timeout / 60_000)
        (if timeout = 60_000 then "" else "s")
  | Some timeout -> Printf.sprintf "%d seconds" (timeout / 1000)

let background_text ~wait status =
  if wait then
    status
    ^ " Do other work meanwhile, or call `wait` when you have nothing else to do; don't poll, sleep, or run it again."
  else
    status
    ^ " You'll be notified when it finishes. Don't poll, sleep, or run it again."

let started_text ~wait id =
  background_text ~wait
    (Printf.sprintf "Script %s started in the background." id)

let still_running_text ~wait ?timeout_ms id =
  background_text ~wait
    (Printf.sprintf
       "Script %s is still running after %s and moved to the background." id
       (waited_text timeout_ms))

let start_job (host : host) ~session_id ?(mode = Codemode.plain_mode) ?diffs code =
  let id = "cm_" ^ Message.Identifier.ascending () in
  let job =
    {
      id;
      session_id;
      started_at = Unix.gettimeofday ();
      status = "running";
      outcome = None;
      claimed = false;
      completed_at = None;
      cancelled = false;
      diffs = Option.value diffs ~default:(make_diff_collector ());
    }
  in
  Mutex.lock jobs_mutex;
  Hashtbl.replace jobs id job;
  Mutex.unlock jobs_mutex;
  (* Repl bindings carry into the job's own host *)
  let bindings =
    if mode.repl then Some (snapshot host ~session_id) else None
  in
  let _thread =
    Thread.create
      (fun () ->
        let outcome =
          try
            if mode.repl then (
              let clone =
                spawn ~runtime:host.runtime ~entries:host.entries
                  ~handler:host.handler ~limits:host.limits ?api:host.api ()
              in
              (match bindings with
              | Some snap -> restore clone ~mode snap
              | None -> ());
              let outcome = execute clone ~session_id ~mode ~diffs:job.diffs code in
              shutdown clone;
              Some outcome)
            else
              (* tool.ts: the execute call is a suspendable Program;
                 its run ID is the job ID, so a handoff snapshot is
                 found again by the wait that resumes it. *)
              let program =
                make_program ~entries:host.entries ~handler:host.handler
                  ?api:host.api ~mode ~session_id ~run_id:id
                  ~limits:host.limits ~hooks:host.hooks
                  ~snapshot_hooks:
                    (Hashtbl.fold
                       (fun name hook acc -> (name, hook) :: acc)
                       host.snapshot_hooks [])
                  ?agent_durable:host.agent_durable ~diffs:job.diffs code
              in
              Hashtbl.iter (set_program_tool_kind program) host.kinds;
              if mode.full then register_running_program id program;
              let result = run_program program in
              unregister_running_program id;
              (match result with
              | Ok (Completed outcome) -> Some outcome
              | Ok (Suspended state) ->
                  ignore (write_snapshot state);
                  Mutex.lock jobs_mutex;
                  job.status <- "suspended";
                  Mutex.unlock jobs_mutex;
                  None
              | Ok Interrupted -> None
              | Error error ->
                  Some
                    (Failure
                       {
                         error = diagnostic "SnapshotError" error.message;
                         logs = [];
                         truncated = false;
                         tool_calls = [];
                       }))
          with exn ->
            Some
              (Failure
                 {
                   error =
                     diagnostic "ExecutionFailure" (Printexc.to_string exn);
                   logs = [];
                   truncated = false;
                   tool_calls = [];
                 })
        in
        Mutex.lock jobs_mutex;
        (match outcome with
        | Some outcome ->
            job.outcome <- Some outcome;
            job.completed_at <- Some (Unix.gettimeofday ());
            if not job.cancelled then
              job.status <-
                (match outcome with
                | Success _ -> "completed"
                | Failure _ -> "error")
        | None -> ());
        let claimed = job.claimed || job.cancelled in
        Mutex.unlock jobs_mutex;
        match outcome with
        | None -> ()
        | Some outcome ->
        if not claimed then
          match !notice_handler with
          | None -> ()
          | Some handler ->
              let calls tool_calls =
                List.map
                  (fun (c : tool_call_record) ->
                    {
                      Codemode.tool = c.name;
                      status = c.status;
                      input = c.input;
                    })
                  tool_calls
              in
              let output, error =
                match outcome with
                | Success { value; warnings; logs; tool_calls; _ } ->
                    ( Some
                        (Codemode.format_result ~ok:true ~value:(Some value)
                           ~error_message:"" ~error_kind:"" ~suggestions:[]
                           ~warnings:
                             (List.map
                                (fun w -> (w.kind, w.message))
                                warnings)
                           ~logs (calls tool_calls)),
                      None )
                | Failure { error; logs; tool_calls; _ } ->
                    ( None,
                      Some
                        (Codemode.format_result ~ok:false ~value:None
                           ~error_message:error.message
                           ~error_kind:error.kind
                           ~suggestions:error.suggestions ~warnings:[] ~logs
                           (calls tool_calls)) )
              in
              (try
                 handler ~session_id ~job_id:id ~status:job.status ~output
                   ~error
               with _ -> ()))
      ()
  in
  job

let running_jobs session_id =
  Mutex.lock jobs_mutex;
  let running =
    Hashtbl.fold
      (fun _ (job : job) acc ->
        if job.session_id = session_id && job.status = "running" then
          { id = job.id; session_id; started_at = job.started_at } :: acc
        else acc)
      jobs []
  in
  Mutex.unlock jobs_mutex;
  List.sort (fun a b -> compare a.started_at b.started_at) running

(* Claim a job's result inline; false when already claimed. *)
(* Every running job, for compaction_jobs outstanding lists. *)
let all_running_jobs () =
  Mutex.lock jobs_mutex;
  let running =
    Hashtbl.fold
      (fun _ (job : job) acc ->
        if job.status = "running" then
          { id = job.id; session_id = job.session_id;
            started_at = job.started_at }
          :: acc
        else acc)
      jobs []
  in
  Mutex.unlock jobs_mutex;
  List.sort (fun a b -> compare a.started_at b.started_at) running

let claim_job id =
  Mutex.lock jobs_mutex;
  let claimed =
    match Hashtbl.find_opt jobs id with
    | Some job when not job.claimed ->
        job.claimed <- true;
        true
    | _ -> false
  in
  Mutex.unlock jobs_mutex;
  claimed

let job_status id =
  Mutex.lock jobs_mutex;
  let status =
    match Hashtbl.find_opt jobs id with
    | Some job -> Some job.status
    | None -> None
  in
  Mutex.unlock jobs_mutex;
  status

let job_files id =
  Mutex.lock jobs_mutex;
  let files =
    match Hashtbl.find_opt jobs id with
    | Some job -> diff_files job.diffs
    | None -> []
  in
  Mutex.unlock jobs_mutex;
  files

type job_snapshot = {
  id : string;
  session_id : string;
  status : string;
  started_at : float;
  completed_at : float option;
  claimed : bool;
  body : string option;
}

let job_body (job : job) =
  match job.outcome with
  | None -> None
  | Some outcome ->
      let calls tool_calls =
        List.map
          (fun (c : tool_call_record) ->
            { Codemode.tool = c.name; status = c.status; input = c.input })
          tool_calls
      in
      Some
        (match outcome with
        | Success { value; warnings; logs; tool_calls; _ } ->
            Codemode.format_result ~ok:true ~value:(Some value)
              ~error_message:"" ~error_kind:"" ~suggestions:[]
              ~warnings:
                (List.map (fun w -> (w.kind, w.message)) warnings)
              ~logs (calls tool_calls)
        | Failure { error; logs; tool_calls; _ } ->
            Codemode.format_result ~ok:false ~value:None
              ~error_message:error.message ~error_kind:error.kind
              ~suggestions:error.suggestions ~warnings:[] ~logs
              (calls tool_calls))

(* All jobs for a session (wait/cancel background list). *)
let job_snapshots session_id =
  Mutex.lock jobs_mutex;
  let snapshots =
    Hashtbl.fold
      (fun _ (job : job) acc ->
        if job.session_id = session_id then
          {
            id = job.id;
            session_id;
            status = job.status;
            started_at = job.started_at;
            completed_at = job.completed_at;
            claimed = job.claimed;
            body = job_body job;
          }
          :: acc
        else acc)
      jobs []
  in
  Mutex.unlock jobs_mutex;
  List.sort (fun a b -> compare a.started_at b.started_at) snapshots

(* Quiet cancel (Job.cancel quiet): a running job settles as
   cancelled and sends no notice; false when already settled or
   claimed (its result still follows). *)
let cancel_job id =
  Mutex.lock jobs_mutex;
  let cancelled =
    match Hashtbl.find_opt jobs id with
    | Some job when job.status = "running" && not job.claimed ->
        job.cancelled <- true;
        job.status <- "cancelled";
        job.completed_at <- Some (Unix.gettimeofday ());
        true
    | _ -> false
  in
  Mutex.unlock jobs_mutex;
  cancelled

(* Blocks until the job settles (or timeout_ms passes) *)
let wait_job ?timeout_ms id =
  let deadline =
    Option.map
      (fun timeout -> Unix.gettimeofday () +. (float_of_int timeout /. 1000.))
      timeout_ms
  in
  let rec loop () =
    Mutex.lock jobs_mutex;
    let outcome =
      match Hashtbl.find_opt jobs id with
      | Some job -> job.outcome
      | None -> None
    in
    let known = Hashtbl.mem jobs id in
    Mutex.unlock jobs_mutex;
    match outcome with
    | Some outcome -> Some outcome
    | None ->
        if not known then None
        else if
          match deadline with
          | Some deadline -> Unix.gettimeofday () >= deadline
          | None -> false
        then None
        else (
          Thread.delay 0.01;
          loop ())
  in
  loop ()

(* catalog.ts + tool.ts catalog(): build the catalog inventory tree
   from host entries (dotted paths nest into namespaces carrying
   their descriptions; pinned tools list with signatures, unpinned
   standalone tools go to Other, namespace tools only via search)
   and render it for the model. *)
let catalog_inventory (entries : tool_entry list) : Codemode.entry list =
  let rec insert (nodes : Codemode.entry list) segments tool ns_desc =
    match segments with
    | [] -> nodes
    | [ name ] ->
        nodes
        @ [
            Codemode.Tool
              {
                Codemode.name;
                description = tool.description;
                signature = tool.signature;
                pinned = tool.pinned;
                order = 0;
              };
          ]
    | name :: rest ->
        let description =
          match ns_desc with
          | d :: _ when d <> "" -> Some d
          | _ -> None
        in
        let rec go = function
          | [] ->
              [
                Codemode.Namespace
                  {
                    name;
                    description;
                    tools =
                      insert [] rest tool
                        (match ns_desc with _ :: tl -> tl | [] -> []);
                  };
              ]
          | Codemode.Namespace ns :: tail when ns.name = name ->
              Codemode.Namespace
                {
                  ns with
                  description =
                    (match ns.description with
                    | Some _ -> ns.description
                    | None -> description);
                  tools =
                    insert ns.tools rest tool
                      (match ns_desc with _ :: tl -> tl | [] -> []);
                }
              :: tail
          | other :: tail -> other :: go tail
        in
        go nodes
  in
  List.fold_left
    (fun nodes (tool : tool_entry) ->
      insert nodes (String.split_on_char '.' tool.path) tool
        tool.namespace_description)
    [] entries

let catalog_text entries =
  Codemode.render_catalog (Codemode.build_catalog (catalog_inventory entries))

(* ---------- execute tool registration (tool.ts) ---------- *)

let tool_name = "execute"
let tool_id = "opencode.tool.execute"

(* The catalog is the core/codemode instructions entry
   (Codemode.instructions_source), never part of the execute
   description (codemode/tool.ts). [entries] is accepted for
   callers that already hold the inventory. *)
let definition ?(mode = Codemode.plain_mode) ?(wait = false) ?entries:_ () :
    Tool_loop.definition =
  {
    name = tool_name;
    id = tool_id;
    description =
      Codemode.execute_description ~full:mode.full ~repl:mode.repl ~wait;
    permission_action = "execute";
    codemode = Tool_loop.Direct;
    namespace = None;
    leaf_name = tool_name;
    idempotent = false;
    pinned = false;
    async_ = None;
    native = None;
    freeform = None;
  }

let input_schema ?(mode = Codemode.plain_mode) () =
  Message.Object
    [
      ("type", Message.String "object");
      ( "properties",
        Message.Object
          ([
             ( "code",
               Message.Object
                 [
                   ("type", Message.String "string");
                   ( "description",
                     Message.String
                       "JavaScript to run in the Code Mode runtime." );
                 ] );
           ]
          @
          if mode.full then
            [
              ( "timeout",
                Message.Object
                  [
                    ("type", Message.String "number");
                    ( "description",
                      Message.String Codemode.full_input_timeout_description );
                  ] );
              ( "background",
                Message.Object
                  [
                    ("type", Message.String "boolean");
                    ( "description",
                      Message.String
                        Codemode.full_input_background_description );
                  ] );
            ]
          else []) );
      ("required", Message.Array [ Message.String "code" ]);
    ]

(* Default tool handler over Tool_loop's registry: inner calls run
   through execute_call so permissions/settlement match direct
   calls. *)
(* Entries for the built-in registry; input/output JSON Schemas
   (name -> schema) generate the exact signatures and searchable
   parameter names. Patch is freeform, as in the original. *)
let registry_entries ?(mode = Codemode.plain_mode) ?(input_schemas = [])
    ?(output_schemas = []) ?(gates = Tool_namespace.all_gates)
    ?artifact_description ?(image = false) ?(video = false)
    ?(extra_entries = []) () =
  (List.filter
    (fun (d : Tool_loop.definition) ->
      (match d.codemode with
      | Tool_loop.Direct -> false
      | Tool_loop.Codemode -> true
      | Tool_loop.Full_codemode -> mode.full)
      && (d.name <> "generate_image" || image)
      && (d.name <> "generate_video" || video)
      &&
      match Tool_namespace.find_effective d.name with
      | Some definition -> Tool_namespace.enabled gates definition
      | None -> true)
    Tool_loop.registry
  |> List.map
    (fun (d : Tool_loop.definition) ->
      entry ~path:(Tool_loop.qualified_path d)
        ~description:
          (if d.name = "opencode_artifact_create" then
             Option.value artifact_description ~default:d.description
           else d.description)
        ~namespace_description:
          (match d.namespace with
          | Some namespace ->
              List.filter_map
                (fun (name, description) ->
                  if
                    name = namespace
                    || String.starts_with ~prefix:(name ^ ".") namespace
                  then Some description
                  else None)
                Tool_namespace.namespace_descriptions
          | None -> [])
        ~freeform:(d.name = "patch")
        ?input_schema:(List.assoc_opt d.name input_schemas)
        ?output_schema:(List.assoc_opt d.name output_schemas)
        ~pinned:d.pinned ())) @ extra_entries

(* Entries from arbitrary tool schemas (MCP/plugin tools):
   (path, description, input schema, output schema, freeform) *)
let entries_of_schemas tools =
  List.map
    (fun (path, description, input_schema, output_schema, freeform) ->
      entry ~path ~description ~freeform ~input_schema ?output_schema ())
    tools

(* ---------- durable shell phases (tool/plugin/shell.ts) ----------

   The shell tool as a durable call: [start] spawns the command in
   the shell registry and returns the JSON data a suspended run
   saves ({shellID, command, timeout, background, automation,
   timeoutBackgrounds}); [wait] settles it in this process or, after
   a resume in another process, reconnects to the command by its
   shell ID, still running or already exited; [cancel] stops it on
   a real interrupt, never on suspend. *)
let codemode_shell_timeout_ms = 10 * 60 * 1000
let codemode_shell_max_timeout_ms = 2 * 60 * 60 * 1000

let shell_durable_phases ~registry ~authorize ~cwd ?session_id
    ?(codemode_timeout = false) () : durable_phases =
  let output_json (info : Shell_registry.info) ~running =
    let raw =
      match
        Shell_registry.output registry info.id ~cursor:(Some 0)
          ~limit:(Some (16 * 1024 * 1024))
      with
      | Some json -> (
          match Json.find "output" json with
          | Some (Json.String text) -> text
          | _ -> "")
      | None -> ""
    in
    let text, truncated =
      if running then (raw, false)
      else Tool_bash.truncate_output ~full_output_path:info.file raw
    in
    ( Message.Object
        ([
           ("shellID", Message.String info.id);
           ( "exitCode",
             match info.exit with
             | Some code -> Message.Int code
             | None -> Message.Null );
         ]
        @ (match info.signal with
           | Some signal -> [ ("signal", Message.String signal) ]
           | None -> [])
        @ [ ("truncated", Message.Bool truncated) ]
        @ (if truncated then
             [ ("fullOutputPath", Message.String info.file) ]
           else [])
        @ (match info.pid with
           | Some pid -> [ ("pid", Message.Int pid) ]
           | None -> [])
        @ [
            ( "wallTimeSeconds",
              Message.Float
                (float_of_int
                   (Option.value info.completed
                      ~default:(Pty.now_ms ())
                   - info.started)
                /. 1000.) );
            ("output", Message.String text);
          ]),
      text,
      truncated )
  in
  let timed_out_message ~command ~timeout ~output ~full_output_path =
    let line =
      match String.split_on_char '\n' (Codemode.trim command) with
      | first :: _ -> first
      | [] -> ""
    in
    let shown =
      if Tui_util.utf8_length line > 80 then Tui_util.utf8_prefix line 80 ^ "\xe2\x80\xa6"
      else line
    in
    String.concat "\n\n"
      ([
         (if not codemode_timeout then
            Printf.sprintf
              "`%s` was stopped at its %d-second timeout. If it needs \
               longer, pass a larger timeout."
              shown (timeout / 1000)
          else if timeout >= codemode_shell_max_timeout_ms then
            Printf.sprintf
              "`%s` was stopped at its %d-second timeout, the maximum."
              shown (timeout / 1000)
          else
            Printf.sprintf
              "`%s` was stopped at its %d-second timeout. If it needs \
               longer, pass a larger timeout (max %d)."
              shown (timeout / 1000) codemode_shell_max_timeout_ms);
         (if output <> "" then
            "Output so far:\n"
            ^ (if output.[String.length output - 1] = '\n' then
                 String.sub output 0 (String.length output - 1)
               else output)
          else "It printed nothing.");
       ]
      @
      match full_output_path with
      | Some path -> [ "Full output: " ^ path ]
      | None -> [])
  in
  {
    start =
      (fun ~key input ->
        let command = string_field input "command" in
        let workdir =
          match field_of input "workdir" with
          | Some (Message.String dir) -> Some dir
          | _ -> None
        in
        let requested =
          match field_of input "timeout" with
          | Some (Message.Int n) -> Some n
          | Some (Message.Float f) -> Some (int_of_float f)
          | _ -> None
        in
        let background =
          match field_of input "background" with
          | Some (Message.Bool b) -> b
          | _ -> false
        in
        let tool_input : Tool_bash.input =
          { command; workdir; timeout = requested; background = Some background }
        in
        let rec authorize_all = function
          | [] -> Ok ()
          | request :: rest -> (
              match authorize request with
              | Ok () -> authorize_all rest
              | Error _ as error -> error)
        in
        match authorize_all (Tool_bash.permission_requests ~cwd tool_input) with
        | Error message -> Error (diagnostic "ToolFailure" message)
        | Ok () ->
            (* A Code Mode command's timeout stops it; only the
               script's own timeout moves it to the background. *)
            let timeout =
              if codemode_timeout then
                min
                  (match requested with
                  | Some t when t > 0 -> t
                  | _ -> codemode_shell_timeout_ms)
                  codemode_shell_max_timeout_ms
              else Option.value requested ~default:0
            in
            let resolved_workdir =
              Tool_bash.resolve ~cwd (Option.value workdir ~default:cwd)
            in
            (match
               Shell_registry.create registry
                 {
                   command;
                   cwd = Some resolved_workdir;
                   timeout_ms = Some timeout;
                   metadata =
                     Json.Object
                       ([
                          ("callID", Json.String key);
                        ]
                       @ (match session_id with
                          | Some id -> [ ("sessionID", Json.String id) ]
                          | None -> [])
                       @ if background then
                           [ ("background", Json.Bool true) ]
                         else []);
                 }
             with
            | Error message ->
                Error
                  (diagnostic "ToolFailure"
                     ("Unable to execute command: " ^ command ^ ": " ^ message))
            | Ok info ->
                Ok
                  (Message.Object
                     [
                       ("shellID", Message.String info.id);
                       ("command", Message.String command);
                       ("timeout", Message.Int timeout);
                       ("background", Message.Bool background);
                       ("automation", Message.Bool false);
                       ("timeoutBackgrounds", Message.Bool false);
                     ])));
    wait =
      (fun ~key:_ data ->
        match field_of data "shellID" with
        | None | Some Message.Null ->
            Error
              (diagnostic "ToolFailure"
                 "The durable shell call has no shell ID.")
        | Some (Message.String id) ->
            if
              String.length id <= 3
              || String.sub id 0 3 <> "sh_"
            then
              Error
                (diagnostic "ToolFailure"
                   (Printf.sprintf
                      "The durable shell call has an invalid shell ID: %s"
                      id))
            else
              let background =
                match field_of data "background" with
                | Some (Message.Bool b) -> b
                | _ -> false
              in
              let rec settle () =
                match Shell_registry.get registry id with
                | None ->
                    Error
                      (diagnostic "ToolFailure"
                         (Printf.sprintf
                            "Shell command %s is no longer available. It \
                             may have been lost with the process daemon \
                             that ran it."
                            id))
                | Some info ->
                    if background || info.status <> "running" then
                      let json, text, truncated =
                        output_json info ~running:(info.status = "running")
                      in
                      if info.status = "timeout" then
                        Error
                          (diagnostic "ToolFailure"
                             (timed_out_message
                                ~command:(string_field data "command")
                                ~timeout:
                                  (match field_of data "timeout" with
                                  | Some (Message.Int n) -> n
                                  | _ -> 0)
                                ~output:text
                                ~full_output_path:
                                  (if truncated then Some info.file
                                   else None)))
                      else Ok json
                    else (
                      Thread.delay 0.01;
                      settle ())
              in
              settle ()
        | Some _ ->
            Error
              (diagnostic "ToolFailure"
                 "The durable shell call has no shell ID."));
    cancel =
      (fun data ->
        match field_of data "shellID" with
        | Some (Message.String id) ->
            ignore (Shell_registry.stop registry id "killed");
            ignore (Shell_registry.release registry id)
        | _ -> ());
  }

(* Register the shell tool's durable phases on a host/program so a
   suspend is allowed once the command has started and resume
   reconnects by shell ID. *)
let register_shell_durable host phases =
  set_tool_kind host "shell" (Durable phases)

(* diffs.ts changes/around: inner edit/patch/write changes join
   the running job's collector (thread-bound, per-job), recorded
   together with one [changed] report. Edit/patch metadata.files
   entries decode one by one (a bad entry drops alone); write
   needs its {path, content} input and the Created/Wrote line. *)
let inner_changes name input settled =
  match settled.Tool_loop.outcome with
  | Tool_loop.Completed { metadata; content; _ } ->
      if name = "edit" || name = "patch" then
        match Option.bind metadata (List.assoc_opt "files") with
        | Some (Message.Array files) ->
            (* diffs.ts ChangedFile: file required; status,
               additions, deletions and patch all optional, status
               defaulting to modified. *)
            let decode file =
              match file with
              | Message.Object fields -> (
                  let opt_string key =
                    match List.assoc_opt key fields with
                    | None -> Some None
                    | Some (Message.String value) -> Some (Some value)
                    | Some _ -> None
                  in
                  let opt_count key =
                    match List.assoc_opt key fields with
                    | None -> Some None
                    | Some (Message.Int n) when n >= 0 -> Some (Some n)
                    | Some (Message.Float value)
                      when value >= 0. && Float.is_integer value ->
                        Some (Some (int_of_float value))
                    | Some _ -> None
                  in
                  match
                    ( List.assoc_opt "file" fields,
                      opt_string "patch",
                      opt_count "additions",
                      opt_count "deletions",
                      opt_string "status" )
                  with
                  | Some (Message.String file), Some patch, Some additions,
                    Some deletions, Some status -> (
                      match status with
                      | None ->
                          Some
                            {
                              file;
                              status = "modified";
                              additions;
                              deletions;
                              patch;
                            }
                      | Some (("added" | "deleted" | "modified") as status)
                        ->
                          Some { file; status; additions; deletions; patch }
                      | Some _ -> None)
                  | _ -> None)
              | _ -> None
            in
            (* diffs.ts flatMaps decodeFile: an undecodable entry
               drops alone, the rest still count. *)
            List.filter_map decode files
        | _ -> []
      else if name = "write" then
        let args =
          match input with
          | Message.Object fields -> (
              match
                ( List.assoc_opt "path" fields,
                  List.assoc_opt "content" fields )
              with
              | Some (Message.String _), Some (Message.String content) ->
                  Some content
              | _ -> None)
          | _ -> None
        in
        let text =
          match content with
          | [ Message.ToolText { text } ] -> Some text
          | _ -> None
        in
        (match (args, text) with
         | Some content_text, Some text
           when not (String.contains text '\n') ->
             let created = "Created file successfully: " in
             let wrote = "Wrote file successfully: " in
             let after prefix =
               if
                 String.length text > String.length prefix
                 && String.sub text 0 (String.length prefix) = prefix
               then
                 Some
                   (String.sub text (String.length prefix)
                      (String.length text - String.length prefix))
               else None
             in
             (match after created with
              | Some file ->
                  let diff =
                    Tool_edit.file_diff ~status:Tool_edit.Added file ""
                      content_text
                  in
                  [
                    {
                      file;
                      status = "added";
                      additions = Some diff.additions;
                      deletions = Some 0;
                      patch = Some diff.patch;
                    };
                  ]
              | None -> (
                  match after wrote with
                  | Some file ->
                      [
                        {
                          file;
                          status = "modified";
                          additions = None;
                          deletions = None;
                          patch = None;
                        };
                      ]
                  | None -> []))
         | _ -> [])
      else []
  | _ -> []

let record_inner_changes name input settled =
  match current_collector () with
  | None -> ()
  | Some collector -> record_diffs collector (inner_changes name input settled)

let registry_handler ?agents (context : Tool_loop.context) =
  let context = { context with Tool_loop.codemode = true } in
  {
    call_tool =
      (fun path input ->
        let name =
          match Tool_namespace.find_path path with
          | Some definition -> Tool_namespace.effective_name definition
          | None -> path
        in
        let call =
          Tool_loop.call ~id:("codemode:" ^ path) ~name input
        in
        let settled = Tool_loop.execute_call context call in
        record_inner_changes name input settled;
        match settled.outcome with
        | Tool_loop.Completed { content; output; _ } -> (
            match output with
            | Some value -> Ok value
            | None ->
                let text =
                  String.concat "\n"
                    (List.filter_map
                       (function
                         | Message.ToolText { text } -> Some text | _ -> None)
                       content)
                in
                Ok (Message.String text))
        | Tool_loop.Failed error ->
            Error (diagnostic "ToolFailure" error.message)
        | Tool_loop.Declined ->
            Error (diagnostic "ToolFailure" Tool_loop.declined_error.message));
    agents;
  }

let format_outcome outcome =
  match outcome with
  | Success { value; warnings; logs; tool_calls; _ } ->
      Codemode.format_result ~ok:true ~value:(Some value) ~error_message:""
        ~error_kind:"" ~suggestions:[] ~warnings:
          (List.map (fun w -> (w.kind, w.message)) warnings)
        ~logs
        (List.map
           (fun (c : tool_call_record) ->
             {
               Codemode.tool = c.name;
               status = c.status;
               input = c.input;
             })
           tool_calls)
  | Failure { error; logs; tool_calls; _ } ->
      Codemode.format_result ~ok:false ~value:None
        ~error_message:error.message ~error_kind:error.kind
        ~suggestions:error.suggestions ~warnings:[] ~logs
        (List.map
           (fun (c : tool_call_record) ->
             {
               Codemode.tool = c.name;
               status = c.status;
               input = c.input;
             })
           tool_calls)

(* ExecuteCall row (codemode/tool.ts): tool/status/input?. *)
let tool_call_json (call : tool_call_record) =
  Message.Object
    ([ ("tool", Message.String call.name);
       ("status", Message.String call.status) ]
    @
    match call.input with
    | Some (Message.Object _ as input) -> [ ("input", input) ]
    | _ -> [])

(* tool.ts publish: progress metadata {toolCalls, files?} — files
   only once the program changed something. *)
let progress_metadata files calls =
  [ ("toolCalls", Message.Array (List.map tool_call_json calls)) ]
  @
  if files = [] then []
  else [ ("files", Message.Array (List.map diff_entry_json files)) ]

type execute_result = {
  text : string;
  job_id : string option;
  files : diff_entry list;
  tool_calls : tool_call_record list;
  error : bool;
}

(* Execute one execute-tool call; background/timeout inputs only in
   full mode, mirroring FullInput and job.ts: background starts at
   once, otherwise the call blocks up to timeout (default 2
   minutes) before the script moves to the background. While the
   call runs in the foreground, diff [changed] reports publish
   progress at most once per 100 ms with a trailing report
   carrying the latest rows (tool.ts record/publish); a settled
   call drops a pending report since its result metadata carries
   the final rows, a failed one flushes it first. Once the script
   moves to the background the call has settled, so no more
   progress is published for it. *)
let execute_tool_full (host : host) ~session_id ?(mode = Codemode.plain_mode)
    ?(wait = false) ?progress input =
  let field name =
    match input with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  match field "code" with
  | Some (Message.String code) ->
      (* Progress publisher state (tool.ts lock/publishedAt/trailing). *)
      let publish_mutex = Mutex.create () in
      let published_at = ref neg_infinity in
      let trailing = ref false in
      let active = ref (progress <> None) in
      let latest = ref ([], []) in
      let publish_locked files calls =
        trailing := false;
        published_at := Unix.gettimeofday ();
        match progress with
        | Some progress ->
            (try progress (progress_metadata files calls) with _ -> ())
        | None -> ()
      in
      let on_changed files calls =
        Mutex.lock publish_mutex;
        latest := (files, calls);
        if !active && not !trailing then begin
          let wait_s = !published_at +. 0.1 -. Unix.gettimeofday () in
          if wait_s <= 0. then publish_locked files calls
          else begin
            trailing := true;
            ignore
              (Thread.create
                 (fun () ->
                   Thread.delay wait_s;
                   Mutex.lock publish_mutex;
                   if !active && !trailing then
                     publish_locked (fst !latest) (snd !latest)
                   else trailing := false;
                   Mutex.unlock publish_mutex)
                 ())
          end
        end;
        Mutex.unlock publish_mutex
      in
      let finish ~flush =
        Mutex.lock publish_mutex;
        if flush && !active && !trailing then
          publish_locked (fst !latest) (snd !latest);
        active := false;
        trailing := false;
        Mutex.unlock publish_mutex
      in
      let collector = make_diff_collector ~on_changed () in
      let settled outcome =
        finish ~flush:false;
        Ok
          {
            text = format_outcome outcome;
            job_id = None;
            files = diff_files collector;
            tool_calls =
              (match outcome with
               | Success { tool_calls; _ } -> tool_calls
               | Failure { tool_calls; _ } -> tool_calls);
            error =
              (match outcome with Failure _ -> true | Success _ -> false);
          }
      in
      if mode.full && handoff_active () then begin
        finish ~flush:false;
        Error Handoff_signal.refused
      end
      else if not mode.full then
        let program =
          make_program ~entries:host.entries ~handler:host.handler
            ?api:host.api ~mode ~session_id ~limits:host.limits
            ~hooks:host.hooks
            ~snapshot_hooks:
              (Hashtbl.fold
                 (fun name hook acc -> (name, hook) :: acc)
                 host.snapshot_hooks [])
            ?agent_durable:host.agent_durable ~diffs:collector code
        in
        (match run_program program with
         | Ok (Completed outcome) -> settled outcome
         | Ok (Suspended state) ->
             ignore (write_snapshot state);
             finish ~flush:true;
             Error Handoff_signal.refused
         | Ok Interrupted ->
             finish ~flush:true;
             Error Handoff_signal.refused
         | Error error ->
             finish ~flush:true;
             Error error.message)
      else if field "background" = Some (Message.Bool true) then
        let job = start_job host ~session_id ~mode ~diffs:collector code in
        finish ~flush:false;
        Ok
          {
            text = started_text ~wait job.id;
            job_id = Some job.id;
            files = [];
            tool_calls = [];
            error = false;
          }
      else
        let timeout_ms =
          match field "timeout" with
          | Some (Message.Int n) -> Some n
          | Some (Message.Float f) -> Some (int_of_float f)
          | _ -> None
        in
        let job = start_job host ~session_id ~mode ~diffs:collector code in
        (match
           wait_job
             ~timeout_ms:(Option.value timeout_ms ~default:block_timeout_ms)
             job.id
         with
         | Some outcome ->
             ignore (claim_job job.id);
             settled outcome
         | None ->
             let calls =
               match collector.diff_calls with
               | Some provider -> (try provider () with _ -> [])
               | None -> []
             in
             finish ~flush:false;
             Ok
               {
                 text = still_running_text ~wait ?timeout_ms job.id;
                 job_id = Some job.id;
                 files = diff_files collector;
                 tool_calls = calls;
                 error = false;
               })
  | _ -> Error "execute requires a string code input."

let execute_tool (host : host) ~session_id ?(mode = Codemode.plain_mode)
    ?(wait = false) input =
  match execute_tool_full host ~session_id ~mode ~wait input with
  | Ok result -> Ok (result.text, result.job_id, result.files)
  | Error _ as error -> error

(* Hook so Tool_loop.execute_call dispatches "execute" when a host
   is registered for the session; runner wiring registers once. *)
let registered : (string, host * Codemode.mode) Hashtbl.t = Hashtbl.create 8

let register ~session_id ~mode host =
  Hashtbl.replace registered session_id (host, mode)

let unregister ~session_id = Hashtbl.remove registered session_id

let dispatch context (call : Tool_loop.call) =
  match Hashtbl.find_opt registered context.Tool_loop.session_id with
  | None ->
      Tool_loop.failed call "tool.execution"
        "No tool named \"execute\" is currently available. Please use a tool from the available tool list."
  | Some (host, mode) -> (
      let progress =
        Option.map
          (fun progress metadata -> progress ~id:call.id metadata)
          context.Tool_loop.progress
      in
      match
        execute_tool_full host ~session_id:context.session_id ~mode ?progress
          call.input
      with
      | Ok result ->
          Tool_loop.settle call
            (Tool_loop.Completed
               {
                 content = [ Message.ToolText { text = result.text } ];
                 (* tool.ts metadata: {toolCalls, error?, files?};
                    a backgrounded script also carries its jobID
                    for the wait/cancel tools. *)
                 metadata =
                   Some
                     ((match result.job_id with
                       | Some id -> [ ("jobID", Message.String id) ]
                       | None -> [])
                     @ progress_metadata result.files result.tool_calls
                     @ if result.error then [ ("error", Message.Bool true) ]
                       else []);
                 output = Some (Message.String result.text);
               })
      | Error message -> Tool_loop.failed call "tool.execution" message)

let () = Tool_loop.execute_hook := Some dispatch

(* job.ts resume: a suspended execute call resumes after a restart
   as the job that was running it, keeping its ID; the snapshot is
   removed once resumed. [None] when no snapshot is saved for it. *)
let resume_job (host : host) ~session_id ~job_id =
  match read_snapshot job_id with
  | None -> None
  | Some state ->
      remove_snapshot job_id;
      let job =
        {
          id = job_id;
          session_id;
          started_at = Unix.gettimeofday ();
          status = "running";
          outcome = None;
          claimed = false;
          completed_at = None;
          cancelled = false;
          diffs = restore_diff_collector state.diffs;
        }
      in
      Mutex.lock jobs_mutex;
      Hashtbl.replace jobs job_id job;
      Mutex.unlock jobs_mutex;
      let _thread =
        Thread.create
          (fun () ->
            let program =
              resume_program ~entries:host.entries ~handler:host.handler
                ?api:host.api ~hooks:host.hooks
                ~snapshot_hooks:
                  (Hashtbl.fold
                     (fun name hook acc -> (name, hook) :: acc)
                     host.snapshot_hooks [])
                ?agent_durable:host.agent_durable state
            in
            let program = { program with diffs = job.diffs } in
            Hashtbl.iter (set_program_tool_kind program) host.kinds;
            if state.mode.full then register_running_program job_id program;
            let result = run_program program in
            unregister_running_program job_id;
            Mutex.lock jobs_mutex;
            (match result with
            | Ok (Completed outcome) ->
                job.outcome <- Some outcome;
                job.status <-
                  (match outcome with
                  | Success _ -> "completed"
                  | Failure _ -> "error")
            | Ok (Suspended suspended) ->
                ignore (write_snapshot suspended);
                job.status <- "suspended"
            | Ok Interrupted -> job.status <- "error"
            | Error _ -> job.status <- "error");
            Mutex.unlock jobs_mutex)
          ()
      in
      Some job
