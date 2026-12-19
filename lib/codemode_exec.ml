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
   interpreter; here OCaml tool-call programs run in-process via
   Codemode_ocaml (the JS host was deleted: no Bun/Node process is
   ever spawned for codemode, and JS/TS programs fail with a
   migration error). Host calls (tools/search, and the retained
   bun_*/fetch/agent authorization plumbing) go through the
   journal below. Suspend/resume is journal replay:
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
   into the execute host (ensure_codemode). The OCaml evaluator
   exposes tools/search/inputs/session_id/log plus the extension
   globals (fetch always; agent/agent_start/worker_*/llm under
   codemode_agents; Bun.* under full codemode), journaled through
   the same reverse calls. Repl mode persists top-level let
   bindings per session on the host (snapshot/restore below);
   closures saved into a snapshot become LostNative placeholders. *)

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
             "%d more under '%s'. Use search { namespace = \"%s\" } to list them."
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

(* ---------- host + journal ---------- *)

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

(* fetch.ts StreamingResponse live body: child process + bytes
   already read past the head. [settle] journals the final
   collected response once the body ends (EOF/cancel/text), so a
   suspend/resume replays it instead of refetching. *)
type fetch_handle = {
  mutable spawned : Http_engine.spawned option;
  mutable prefix : string;
  deadline : float;
  mutable done_ : bool;
  mutable read_any : bool;
  collected : Buffer.t;
  mutable settle : (Message.json -> unit) option;
  mutable head_json : Message.json;
}

type host = {
  entries : tool_entry list;
  handler : handler;
  mutable limits : limits;
  mutable calls : tool_call_record list;
  mutable call_count : int;
  api : api_fn option;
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
  (* repl.ts warm sessions: top-level bindings per session, kept
     in memory on the host (the cli host lives per session). *)
  mutable repl_bindings :
    (string, (string * Codemode_ocaml.value) list) Hashtbl.t;
  mutable repl_mutex : Mutex.t;
  (* Epoch captured by the running cell's repl_get; repl_put
     discards its write when forget/release moved the epoch. *)
  mutable repl_cell_epoch : (string * int) option;
  (* Session working directory (path.ts workingContext). *)
  mutable directory : string;
  (* repl.ts persistence: SQLite store + agents profile for the
     codemode_repl_session row; None = memory only (tests). *)
  mutable repl_db : Sqlite_store.t option;
  mutable repl_agents : bool;
  (* Per-cell input bindings (tool.ts bindings): seed env only,
     never persisted into repl_bindings. *)
  mutable seed_bindings : (string * Codemode_ocaml.value) list;
  fetch_handles : (string, fetch_handle) Hashtbl.t;
  mutable fetch_counter : int;
  (* repl.ts pendingMessageIDs: the message whose cell is running,
     for visible_seq at commit. *)
  mutable repl_message_id : string option;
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

let set_directory host directory = host.directory <- directory

let set_repl_db host db ~agents =
  host.repl_db <- Some db;
  host.repl_agents <- agents

(* repl.ts modeKey + build identity for the metadata column: a row
   written under another profile/build is discarded on load. *)
let repl_mode_key host =
  "full:" ^ if host.repl_agents then "agents" else "plain"

let repl_build = "ocaml-1"

let binding_to_json = function
  | Codemode_ocaml.Json json -> json
  | Codemode_ocaml.Closure _ | Codemode_ocaml.Builtin _
  | Codemode_ocaml.Response _ ->
      Message.Object [ ("$lostNative", Message.Bool true) ]

(* Root blob encoding: tagged per binding so user data that happens
   to look like {$lostNative:true} round-trips as data. *)
let repl_root_encode bindings =
  Codemode.json_compact
    (Message.Object
       [
         ("v", Message.Int 1);
         ( "bindings",
           Message.Object
             (List.map
                (fun (name, value) ->
                  ( name,
                    match value with
                    | Codemode_ocaml.Json json ->
                        Message.Object [ ("data", json) ]
                    | Codemode_ocaml.Closure _ | Codemode_ocaml.Builtin _
                    | Codemode_ocaml.Response _ ->
                        Message.Object [ ("lostNative", Message.Bool true) ] ))
                bindings) );
       ])

let repl_root_decode root =
  match Json.parse root with
  | Error _ -> None
  | Ok json -> (
      match message_of_json json with
      | Message.Object fields -> (
          match List.assoc_opt "bindings" fields with
          | Some (Message.Object entries) ->
              Some
                (List.filter_map
                   (fun (name, entry) ->
                     match entry with
                     | Message.Object [ ("data", json) ] ->
                         Some (name, Codemode_ocaml.Json json)
                     | Message.Object [ ("lostNative", Message.Bool true) ] ->
                         Some (name, Codemode_ocaml.Builtin "lostNative")
                     | _ -> None)
                   entries)
          | _ -> None)
      | _ -> None)

let repl_delete_row host ~session_id =
  match host.repl_db with
  | None -> ()
  | Some db ->
      ignore
        (Sqlite_store.exec db
           ("DELETE FROM codemode_repl_session WHERE session_id = "
           ^ Sqlite_store.sql_text session_id ^ ";"))

(* repl.ts saveRow: one row per session, metadata {mode, build}.
   Save failures keep the in-memory bindings (dirty retry next
   cell) instead of failing the execute call. *)
(* repl.ts global warm registry: one epoch + warm table for the
   whole process (makeGlobalNode), however many per-session hosts
   the cli caches. forget bumps the epoch (tombstone kept), so a
   cell or restore that started before a revert/delete cannot
   write its bindings back. Warm entries cap at 64 sessions /
   256MiB / 30min idle, LRU first, current session kept. *)
let repl_epochs : (string, int) Hashtbl.t = Hashtbl.create 16
let repl_warm : (string, float * int) Hashtbl.t = Hashtbl.create 16
let repl_registry_mutex = Mutex.create ()
let repl_hosts : host list ref = ref []

let repl_epoch session_id =
  Mutex.lock repl_registry_mutex;
  let epoch = Option.value (Hashtbl.find_opt repl_epochs session_id) ~default:0 in
  Mutex.unlock repl_registry_mutex;
  epoch

let repl_bump_epoch session_id =
  Mutex.lock repl_registry_mutex;
  let epoch = Option.value (Hashtbl.find_opt repl_epochs session_id) ~default:0 in
  Hashtbl.replace repl_epochs session_id (epoch + 1);
  Hashtbl.remove repl_warm session_id;
  Mutex.unlock repl_registry_mutex

let repl_register_host host =
  Mutex.lock repl_registry_mutex;
  if not (List.exists (fun h -> h == host) !repl_hosts) then
    repl_hosts := host :: !repl_hosts;
  Mutex.unlock repl_registry_mutex

let repl_evict_warm ~keep =
  let now = Unix.gettimeofday () in
  Mutex.lock repl_registry_mutex;
  let entries =
    Hashtbl.fold (fun id (used, bytes) acc -> (id, used, bytes) :: acc)
      repl_warm []
  in
  let total = List.fold_left (fun acc (_, _, bytes) -> acc + bytes) 0 entries in
  let sorted = List.sort (fun (_, a, _) (_, b, _) -> compare a b) entries in
  let evict = ref [] in
  let count = ref (List.length entries) in
  let bytes_left = ref total in
  List.iter
    (fun (id, used, bytes) ->
      if id <> keep
         && (now -. used > 1800. || !count > 64 || !bytes_left > 256 * 1024 * 1024)
      then begin
        evict := id :: !evict;
        decr count;
        bytes_left := !bytes_left - bytes;
        Hashtbl.remove repl_warm id
      end)
    sorted;
  let hosts = !repl_hosts in
  Mutex.unlock repl_registry_mutex;
  List.iter
    (fun id ->
      List.iter
        (fun host ->
          Mutex.lock host.repl_mutex;
          Hashtbl.remove host.repl_bindings id;
          Mutex.unlock host.repl_mutex)
        hosts)
    !evict

let repl_touch_warm ~session_id ~bytes =
  Mutex.lock repl_registry_mutex;
  Hashtbl.replace repl_warm session_id (Unix.gettimeofday (), bytes);
  Mutex.unlock repl_registry_mutex;
  repl_evict_warm ~keep:session_id

let repl_warm_count () =
  Mutex.lock repl_registry_mutex;
  let count = Hashtbl.length repl_warm in
  Mutex.unlock repl_registry_mutex;
  count

let repl_commit host ~session_id bindings =
  match host.repl_db with
  | None -> ()
  | Some db ->
      if bindings = [] then repl_delete_row host ~session_id
      else
        let root = repl_root_encode bindings in
        let metadata =
          Codemode.json_compact
            (Message.Object
               [
                 ("mode", Message.String (repl_mode_key host));
                 ("build", Message.String repl_build);
               ])
        in
        (* repl.ts visibleSeq: seq of the newest message whose cell
           fed this snapshot; never moves backwards. *)
        let visible_seq =
          match host.repl_message_id with
          | Some message_id -> (
              match Sqlite_store.message_seq db session_id message_id with
              | Some seq -> seq
              | None -> 0)
          | None -> 0
        in
        ignore
          (Sqlite_store.exec db
             (Printf.sprintf
                "INSERT INTO codemode_repl_session (session_id, visible_seq, root_blob, bytes, metadata, time_updated) VALUES (%s, %d, %s, %d, %s, %Ld) ON CONFLICT(session_id) DO UPDATE SET visible_seq = MAX(visible_seq, excluded.visible_seq), root_blob = excluded.root_blob, bytes = excluded.bytes, metadata = excluded.metadata, time_updated = excluded.time_updated;"
                (Sqlite_store.sql_text session_id)
                visible_seq
                (Sqlite_store.sql_text root)
                (String.length root)
                (Sqlite_store.sql_text metadata)
                (Message.now_ms ())))

(* repl.ts restore: mode/build mismatch or an undecodable root
   discards the row (fresh + replaced); a DB read error keeps it. *)
let repl_load host ~session_id =
  match host.repl_db with
  | None -> []
  | Some db -> (
      match
        Sqlite_store.query_one db [ "root_blob"; "metadata" ]
          ("FROM codemode_repl_session WHERE session_id = "
          ^ Sqlite_store.sql_text session_id)
      with
      | Error _ -> []
      | Ok None -> []
      | Ok (Some [ Some root; metadata ]) ->
          let metadata_ok =
            match metadata with
            | Some text -> (
                match Json.parse text with
                | Ok json -> (
                    match message_of_json json with
                    | Message.Object fields ->
                        List.assoc_opt "mode" fields
                        = Some (Message.String (repl_mode_key host))
                        && List.assoc_opt "build" fields
                           = Some (Message.String repl_build)
                    | _ -> false)
                | Error _ -> false)
            | None -> false
          in
          if not metadata_ok then (
            repl_delete_row host ~session_id;
            [])
          else
            (match repl_root_decode root with
             | Some bindings -> bindings
             | None ->
                 repl_delete_row host ~session_id;
                 [])
      | Ok (Some _) -> [])

let repl_get host ~session_id =
  repl_register_host host;
  let epoch = repl_epoch session_id in
  host.repl_cell_epoch <- Some (session_id, epoch);
  Mutex.lock host.repl_mutex;
  let cached = Hashtbl.find_opt host.repl_bindings session_id in
  Mutex.unlock host.repl_mutex;
  match cached with
  | Some bindings ->
      repl_touch_warm ~session_id
        ~bytes:(600 * 1024 + String.length (repl_root_encode bindings));
      bindings
  | None ->
      let bindings = repl_load host ~session_id in
      (* A forget/release during the load wins: do not resurrect. *)
      if repl_epoch session_id <> epoch then bindings
      else begin
        Mutex.lock host.repl_mutex;
        let result =
          match Hashtbl.find_opt host.repl_bindings session_id with
          | Some existing -> existing
          | None ->
              Hashtbl.replace host.repl_bindings session_id bindings;
              bindings
        in
        Mutex.unlock host.repl_mutex;
        repl_touch_warm ~session_id
          ~bytes:(600 * 1024 + String.length (repl_root_encode result));
        result
      end

let repl_put host ~session_id bindings =
  repl_register_host host;
  (* Epoch guard: a cell that started before forget/release
     (revert commit, session delete) must not write back. *)
  let stale =
    match host.repl_cell_epoch with
    | Some (id, epoch) when id = session_id -> repl_epoch session_id <> epoch
    | _ -> false
  in
  if stale then ()
  else begin
    Mutex.lock host.repl_mutex;
    let base =
      Option.value (Hashtbl.find_opt host.repl_bindings session_id)
        ~default:[]
    in
    let merged =
      List.fold_left
        (fun acc (name, value) -> (name, value) :: List.remove_assoc name acc)
        base bindings
      |> List.rev
    in
    Hashtbl.replace host.repl_bindings session_id merged;
    Mutex.unlock host.repl_mutex;
    repl_commit host ~session_id merged;
    repl_touch_warm ~session_id
      ~bytes:(600 * 1024 + String.length (repl_root_encode merged))
  end

(* repl.ts forget: drop the warm in-memory bindings only; the
   persisted row stays (revert stage/clear). *)
let repl_forget host ~session_id =
  repl_bump_epoch session_id;
  Mutex.lock host.repl_mutex;
  Hashtbl.remove host.repl_bindings session_id;
  Mutex.unlock host.repl_mutex

let repl_delete_persisted db ~session_id =
  ignore
    (Sqlite_store.exec db
       ("DELETE FROM codemode_repl_session WHERE session_id = "
       ^ Sqlite_store.sql_text session_id ^ ";"));
  ignore
    (Sqlite_store.exec db
       ("DELETE FROM codemode_repl_blob_ref WHERE session_id = "
       ^ Sqlite_store.sql_text session_id ^ ";"));
  (* Blob rows no session references any more are released. *)
  ignore
    (Sqlite_store.exec db
       "DELETE FROM codemode_repl_blob WHERE hash NOT IN (SELECT hash FROM codemode_repl_blob_ref);")

(* repl.ts releaseSession: forget + delete persisted state. *)
let repl_release_session host db ~session_id =
  repl_forget host ~session_id;
  repl_delete_persisted db ~session_id

(* repl.ts releaseFrom: drop persisted state whose latest cell is
   at or after [seq] (revert commit boundary). *)
let repl_release_from host db ~session_id ~seq =
  repl_forget host ~session_id;
  match
    Sqlite_store.query_one db [ "visible_seq" ]
      ("FROM codemode_repl_session WHERE session_id = "
      ^ Sqlite_store.sql_text session_id)
  with
  | Ok (Some [ Some visible ]) -> (
      match int_of_string_opt visible with
      | Some visible when visible >= seq ->
          repl_delete_persisted db ~session_id
      | _ -> ())
  | _ -> ()

(* repl.ts fork: share the source snapshot + blob refs with the
   target when forked at or after its latest cell
   (visible_seq <= through_seq); earlier forks start empty. *)
let repl_fork host db ~source_id ~target_id ~through_seq =
  match through_seq with
  | None -> ()
  | Some through_seq ->
      repl_forget host ~session_id:target_id;
      if source_id <> target_id then
        match
          Sqlite_store.query_one db [ "visible_seq" ]
            ("FROM codemode_repl_session WHERE session_id = "
            ^ Sqlite_store.sql_text source_id)
        with
        | Ok (Some [ Some visible ]) -> (
            match int_of_string_opt visible with
            | Some visible when visible <= through_seq ->
                repl_delete_persisted db ~session_id:target_id;
                ignore
                  (Sqlite_store.exec db
                     (Printf.sprintf
                        "INSERT INTO codemode_repl_session (session_id, visible_seq, root_blob, bytes, metadata, time_updated) SELECT %s, visible_seq, root_blob, bytes, metadata, time_updated FROM codemode_repl_session WHERE session_id = %s ON CONFLICT(session_id) DO UPDATE SET visible_seq = excluded.visible_seq, root_blob = excluded.root_blob, bytes = excluded.bytes, metadata = excluded.metadata, time_updated = excluded.time_updated;"
                        (Sqlite_store.sql_text target_id)
                        (Sqlite_store.sql_text source_id)));
                ignore
                  (Sqlite_store.exec db
                     (Printf.sprintf
                        "INSERT OR IGNORE INTO codemode_repl_blob_ref (session_id, hash) SELECT %s, hash FROM codemode_repl_blob_ref WHERE session_id = %s;"
                        (Sqlite_store.sql_text target_id)
                        (Sqlite_store.sql_text source_id)))
            | _ -> ())
        | _ -> ()

(* repl.ts isEmpty (persisted side): no row, or a row from another
   mode/build, counts empty. *)
let repl_is_empty host db ~session_id =
  Mutex.lock host.repl_mutex;
  let warm =
    match Hashtbl.find_opt host.repl_bindings session_id with
    | Some (_ :: _) -> true
    | _ -> false
  in
  Mutex.unlock host.repl_mutex;
  if warm then false
  else
    match
      Sqlite_store.query_one db [ "metadata" ]
        ("FROM codemode_repl_session WHERE session_id = "
        ^ Sqlite_store.sql_text session_id)
    with
    | Ok (Some [ Some text ]) -> (
        match Json.parse text with
        | Ok json -> (
            match message_of_json json with
            | Message.Object fields ->
                List.assoc_opt "mode" fields
                <> Some (Message.String (repl_mode_key host))
                || List.assoc_opt "build" fields
                   <> Some (Message.String repl_build)
            | _ -> true)
        | Error _ -> true)
    | _ -> true

(* OCaml codemode only: creating a host never spawns Bun/Node.
   [?runtime] is accepted and ignored for call-site compatibility
   (it named the deleted JS host executable). *)
(* repl.ts EMPTY_NOTICE / needsEmptyNotice: after a completed
   compaction or execute call, an empty REPL must tell the model
   once that earlier bindings do not exist here. *)
let empty_notice =
  "The Code Mode REPL is empty: variables, functions, and classes from \
   earlier execute calls do not exist here (even if a compaction summary \
   lists them). Redefine what you need before using it, and check before \
   repeating side-effecting actions."

let needs_empty_notice messages =
  let rec scan = function
    | [] -> false
    | Message.Synthetic message :: rest ->
        let notice =
          match message.base.Message.metadata with
          | Some metadata -> List.assoc_opt "notice" metadata
          | None -> None
        in
        if notice = Some (Message.String "repl-reset") then false
        else scan rest
    | Message.Compaction { status = Message.Compaction_completed _; _ } :: _ ->
        true
    | Message.Assistant message :: rest ->
        if
          List.exists
            (function
              | Message.Tool { name = "execute"; state = Message.Completed _; _ } ->
                  true
              | _ -> false)
            message.content
        then true
        else scan rest
    | _ :: rest -> scan rest
  in
  scan (List.rev messages)

let spawn ?runtime:_ ~entries ~handler ?(limits = no_limits) ?api () =
  validate_limits limits;
  {
    entries;
    handler;
    limits;
    calls = [];
    call_count = 0;
    api;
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
    repl_bindings = Hashtbl.create 4;
    repl_mutex = Mutex.create ();
    repl_cell_epoch = None;
    directory = "";
    repl_db = None;
    repl_agents = false;
    seed_bindings = [];
    fetch_handles = Hashtbl.create 4;
    fetch_counter = 0;
    repl_message_id = None;
  }

(* No host process to stop; kept for call-site compatibility. *)
let shutdown _host = ()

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
  let written = string_field params "path" in
  (* Authorization resolves the written path against the session
     directory (cli file_authorize, bun.ts authorizeRead target);
     the filesystem work must land on that same target, not on the
     process cwd.  Resolve once here and use the absolute path for
     every open/stat/unlink/write below, keeping the written form
     for authorization and error messages. *)
  let base =
    if host.directory = "" then Sys.getcwd () else host.directory
  in
  let path = Tool_read.resolve ~cwd:base written in
  let run ~action ~syscall body =
    match bun_authorize host ~action ~path:written with
    | Error message -> Error (diagnostic "ExecutionFailure" message)
    | Ok () -> (
        try Ok (body ())
        with exn -> Error (bun_node_error syscall written exn))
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
  | "bun_write" -> (
      (* bun.ts write data whitelist: string/number/bool convert to
         text; anything else is the original TypeError, never a
         silent empty write. *)
      match field_of params "data" with
      | Some (Message.Object _ | Message.Array _ | Message.Null) ->
          Error
            (diagnostic "ExecutionFailure"
               "Bun.write expects a string, a Uint8Array, an ArrayBuffer, a BunFile, or a Response as the data to write.")
      | _ ->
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
              let data =
                match field_of params "data" with
                | Some (Message.String data) -> data
                | Some (Message.Int n) -> string_of_int n
                | Some (Message.Float f) -> Printf.sprintf "%g" f
                | Some (Message.Bool b) -> string_of_bool b
                | _ -> ""
              in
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
              Message.Int (String.length data))))
  | "bun_glob" -> (
      (* bun.ts Glob: pattern + scan({cwd,dot,absolute,onlyFiles})
         returning matched path strings; unsupported options throw
         the original TypeError wording. No pattern keeps the
         legacy directory listing shape. *)
      let unknown =
        match params with
        | Message.Object fields ->
            List.find_opt
              (fun (name, _) ->
                not
                  (List.mem name
                     [ "pattern"; "cwd"; "dot"; "absolute"; "onlyFiles"; "path" ]))
              fields
        | _ -> None
      in
      match unknown with
      | Some (name, _) ->
          Error
            (diagnostic "ExecutionFailure"
               (Printf.sprintf
                  "A Bun.Glob scan does not support the \"%s\" option in Code Mode. Supported options: cwd, dot, absolute, onlyFiles."
                  name))
      | None ->
          let written_cwd = string_field params "cwd" in
          let written_cwd = if written_cwd = "" then "." else written_cwd in
          (* Same session-directory base as authorization, as for
             the file operations above. *)
          let cwd = Tool_read.resolve ~cwd:base written_cwd in
          (match bun_authorize host ~action:"read" ~path:written_cwd with
           | Error message -> Error (diagnostic "ExecutionFailure" message)
           | Ok () -> (
               try
                 let dot = field_of params "dot" = Some (Message.Bool true) in
                 let pattern =
                   match field_of params "pattern" with
                   | Some (Message.String pattern) -> Some pattern
                   | _ -> None
                 in
                 let only_files =
                   field_of params "onlyFiles" <> Some (Message.Bool false)
                 in
                 let absolute =
                   field_of params "absolute" = Some (Message.Bool true)
                 in
                 let entries = ref [] in
                 let rec walk dir prefix =
                   let names =
                     try Sys.readdir dir
                     with _ -> if prefix = "" then raise Exit else [||]
                   in
                   Array.iter
                     (fun name ->
                       let rel =
                         if prefix = "" then name else prefix ^ "/" ^ name
                       in
                       let full = Filename.concat dir name in
                       let kind =
                         try (Unix.lstat full).Unix.st_kind
                         with _ -> Unix.S_REG
                       in
                       let type_ =
                         match kind with
                         | Unix.S_LNK -> "symlink"
                         | Unix.S_DIR -> "directory"
                         | _ -> "file"
                       in
                       let hidden =
                         String.length name > 0 && name.[0] = '.'
                       in
                       (match pattern with
                        | None ->
                            entries :=
                              Message.Object
                                [
                                  ("path", Message.String rel);
                                  ("type", Message.String type_);
                                ]
                              :: !entries
                        | Some pattern ->
                            if
                              (not only_files || type_ <> "directory")
                              && (dot || not hidden)
                              && Codemode_path.matches_glob
                                   Codemode_path.Posix rel pattern
                            then
                              entries :=
                                Message.String
                                  (if absolute then
                                     Codemode_path.resolve Codemode_path.Posix
                                       ~base [ cwd; rel ]
                                   else rel)
                                :: !entries);
                       if type_ = "directory" && (dot || not hidden) then
                         walk full rel)
                     names
                 in
                 walk cwd "";
                 Ok (Message.Array (List.rev !entries))
               with exn -> Error (bun_node_error "scandir" written_cwd exn))))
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

(* Run one admitted host call synchronously and return its outcome
   (the deleted JS host received it over NDJSON; the OCaml evaluator
   calls in-process, on [all] threads for parallel calls). Admission
   (seq, journal, limit) happens in [admit]/[over_limit] before. *)
let reverse_call host run entry method_name params =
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
  outcome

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

(* Language dispatch: OPENCODE_CODEMODE=ocaml|js forces a language
   (js now only selects the migration error below); otherwise the
   Codemode_ocaml.looks_like_ocaml heuristic decides. Every entry
   point (execute, compile, run_program) dispatches through here. *)
let codemode_language code =
  match Sys.getenv_opt "OPENCODE_CODEMODE" with
  | Some "js" -> `Js
  | Some "ocaml" -> `Ocaml
  | _ -> if Codemode_ocaml.looks_like_ocaml code then `Ocaml else `Js

(* JS/TS codemode programs are never run or silently skipped: the
   Bun/Node host is deleted, so they fail with this migration error
   (same style as the JS/TS plugin migration error). *)
let js_migration_diagnostic =
  diagnostic "ExecutionFailure"
    "JS/TS codemode program is not supported: opencode-fast removed \
     the Bun/Node codemode runtime. Migrate the program to OCaml \
     codemode: let result = tools.read {|{\"path\":\"README.md\"}|} in \
     return result (tools.<path> <input>, search \"query\", \
     inputs.<name>, session_id, log \"msg\")."

let js_migration_failure =
  Failure
    { error = js_migration_diagnostic; logs = []; truncated = false; tool_calls = [] }

let compile _host code =
  match Codemode.parse_input_blocks code with
  | Error e -> Error (diagnostic ~line:e.line ~column:e.column e.kind e.message)
  | Ok parsed -> (
      match codemode_language parsed.Codemode.code with
      | `Js -> Error js_migration_diagnostic
      | `Ocaml -> (
          try
            ignore (Codemode_ocaml.parse parsed.Codemode.code);
            Ok ()
          with Codemode_ocaml.Eval_error message ->
            Error (diagnostic "ParseError" message)))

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

(* ---------- OCaml codemode ---------- *)


(* ---------- extension globals (fetch / agents / bun) ---------- *)

(* fetch.ts response shape for the OCaml surface: the streaming
   response's data fields plus the body text (json_of_string it). *)
let merge_headers headers =
  List.fold_left
    (fun acc (name, value) ->
      match List.assoc_opt name acc with
      | Some existing ->
          (name, existing ^ ", " ^ value)
          :: List.remove_assoc name acc
      | None -> acc @ [ (name, value) ])
    [] headers

(* fetch.ts StreamingResponse data fields; [body] is present only
   once collected (journal replay / settled), [__handle] names the
   live body for fetch_read/fetch_text/fetch_cancel. *)
let fetch_response_json ?(reason = "") ?handle ~status ~headers ~url
    ~redirected ~body () =
  Message.Object
    ([
       ("status", Message.Int status);
       ( "statusText",
         Message.String
           (if reason <> "" then reason else Http_server.reason status) );
       ("ok", Message.Bool (status >= 200 && status < 300));
       ( "headers",
         Message.Object
           (List.map
              (fun (name, value) -> (name, Message.String value))
              (merge_headers headers)) );
       ("url", Message.String url);
       ("redirected", Message.Bool redirected);
     ]
    @ (match body with
       | Some body -> [ ("body", Message.String body) ]
       | None -> [])
    @
    match handle with
    | Some handle -> [ ("__handle", Message.String handle) ]
    | None -> [])
let fetch_init args =
  let url, init =
    match args with
    | Message.String url :: init :: _ -> (url, init)
    | [ Message.String url ] -> (url, Message.Object [])
    | _ -> ("", Message.Object [])
  in
  let field name = field_of init name in
  let method_ =
    match field "method" with
    | None -> Ok "GET"
    | Some (Message.String m) -> Ok (String.uppercase_ascii m)
    | Some _ -> Error "fetch method must be a string"
  in
  let stringify = function
    | Message.String s -> Some s
    | Message.Int n -> Some (string_of_int n)
    | Message.Float f -> Some (Printf.sprintf "%g" f)
    | Message.Bool b -> Some (string_of_bool b)
    | _ -> None
  in
  let headers =
    match field "headers" with
    | None | Some Message.Null -> Ok []
    | Some (Message.Object fields) ->
        List.fold_left
          (fun acc (name, value) ->
            match (acc, stringify value) with
            | Ok pairs, Some value -> Ok (pairs @ [ (name, value) ])
            | Ok _, None ->
                Error
                  (Printf.sprintf
                     "The \"headers.%s\" property must be of type string"
                     name)
            | Error _, _ -> acc)
          (Ok []) fields
    | Some (Message.Array pairs) ->
        List.fold_left
          (fun acc pair ->
            match (acc, pair) with
            | Ok pairs, Message.Array [ Message.String name; value ] -> (
                match stringify value with
                | Some value -> Ok (pairs @ [ (name, value) ])
                | None ->
                    Error "The \"headers\" entries must be string pairs")
            | Ok _, _ -> Error "The \"headers\" entries must be string pairs"
            | Error _, _ -> acc)
          (Ok []) pairs
    | Some _ -> Error "The \"headers\" property must be an object or array"
  in
  (* fetch.ts: body whitelist, checked before permission; null is
     no body; GET/HEAD with a body is rejected by global fetch. *)
  let body =
    match field "body" with
    | None | Some Message.Null -> Ok None
    | Some (Message.String body) -> Ok (Some body)
    | Some _ ->
        Error
          "A fetch body must be a string, a Uint8Array, an ArrayBuffer,            URLSearchParams, or a file from Bun.file()."
  in
  let redirect =
    match field "redirect" with
    | None -> Ok "follow"
    | Some (Message.String ("follow" | "manual" | "error" as r)) -> Ok r
    | Some (Message.String r) ->
        Error
          (Printf.sprintf
             "The \"redirect\" property must be \"follow\", \"manual\", or               \"error\", got \"%s\""
             r)
    | Some _ -> Error "The \"redirect\" property must be a string"
  in
  match (method_, headers, body, redirect) with
  | Error message, _, _, _ -> Error message
  | _, Error message, _, _ -> Error message
  | _, _, Error message, _ -> Error message
  | _, _, _, Error message -> Error message
  | Ok method_, Ok headers, Ok body, Ok redirect ->
      if (method_ = "GET" || method_ = "HEAD") && body <> None then
        Error "Request with GET/HEAD method cannot have body"
      else Ok (url, method_, headers, body, redirect)

(* Resolve a redirect Location against the current URL (RFC 3986
   subset: absolute, scheme-relative, absolute-path, relative). *)
let resolve_location base location =
  if Codemode_fetch.scheme_of location <> None then location
  else
    let origin = Codemode_fetch.origin_of base in
    if String.length location >= 2 && String.sub location 0 2 = "//" then
      let scheme =
        match String.index_opt base ':' with
        | Some i -> String.sub base 0 i
        | None -> "https"
      in
      scheme ^ ":" ^ location
    else if location <> "" && location.[0] = '/' then origin ^ location
    else
      let path =
        let after_origin =
          String.sub base (String.length origin)
            (String.length base - String.length origin)
        in
        match String.rindex_opt after_origin '/' with
        | Some i -> String.sub after_origin 0 (i + 1)
        | None -> "/"
      in
      origin ^ path ^ location

(* fetch.ts request loop: manual redirects, each hop checked
   (assertNotDenied), 30s timeout, redirected() method/header
   rules. [check ~url ~redirected_from] is the per-hop gate. *)
let perform_fetch host
    ~(check : url:string -> redirected_from:string -> (unit, string) result)
    ~(url : string) ~(method_ : string)
    ~(headers : (string * string) list) ~(body : string option)
    ~(redirect : string) : (Message.json, diagnostic) result =
  let deadline =
    Unix.gettimeofday () +. (float_of_int Codemode_fetch.timeout_ms /. 1000.)
  in
  let rec loop ~redirects ~target ~method_ ~headers ~body =
    let curl_argv _config head =
      [ "curl"; "-q"; "-sS"; "-D"; head; "-N"; "--compressed";
        "--max-redirs"; "0"; "-X"; method_ ]
      @ List.concat_map (fun (name, value) -> [ "-H"; name ^ ": " ^ value ]) headers
      @ (match body with Some _ -> [ "--data-binary"; "@-" ] | None -> [])
      @ [ "--"; target ]
    in
    match
      Http_engine.spawn_stream ~method_ ~url:target ~headers ~body ~redirects:0
        ~curl_argv ()
    with
    | Error message -> Error (diagnostic "ExecutionFailure" message)
    | Ok spawned -> (
        match Http_engine.read_head ~deadline spawned with
        | Error Http_engine.Timeout ->
            Http_engine.abort_stream spawned;
            Error
              (diagnostic "ExecutionFailure"
                 (Printf.sprintf "fetch timed out after %dms"
                    Codemode_fetch.timeout_ms))
        | Error (Http_engine.Eof_without_head detail) ->
            let status, stderr = Http_engine.finish_stream spawned in
            let detail =
              if detail <> "" then detail else String.trim stderr
            in
            Error
              (diagnostic "ExecutionFailure"
                 (if detail <> "" then detail
                  else
                    Printf.sprintf "fetch failed with exit code %d"
                      (Http_engine.exit_code status)))
        | Ok head ->
            let status = head.Http_engine.status in
            let response_headers = head.Http_engine.headers in
            let location = List.assoc_opt "location" response_headers in
            if
              (not (Codemode_fetch.is_redirect_status status))
              || location = None || redirect = "manual"
            then begin
              host.fetch_counter <- host.fetch_counter + 1;
              let handle_id =
                Printf.sprintf "fetch-%d" host.fetch_counter
              in
              let json =
                fetch_response_json ~reason:head.Http_engine.reason
                  ~handle:handle_id ~status ~headers:response_headers
                  ~url:target ~redirected:(redirects > 0) ~body:None ()
              in
              Hashtbl.replace host.fetch_handles handle_id
                {
                  spawned = Some spawned;
                  prefix = head.Http_engine.prefix;
                  deadline;
                  done_ = false;
                  read_any = false;
                  collected = Buffer.create 8192;
                  settle = None;
                  head_json = json;
                };
              Ok json
            end
            else begin
              (* fetch.ts: response.body?.cancel() on redirect hops;
                 the hop body is never downloaded. *)
              Http_engine.abort_stream spawned;
              if redirect = "error" then
                Error
                  (diagnostic "ExecutionFailure"
                     (Printf.sprintf
                        "fetch got a redirect from %s with redirect: \"error\"."
                        target))
              else if redirects >= Codemode_fetch.max_redirects then
                Error
                  (diagnostic "ExecutionFailure"
                     (Printf.sprintf "Too many redirects (more than %d)"
                        Codemode_fetch.max_redirects))
              else
                let next =
                  Codemode_fetch.strip_fragment
                    (resolve_location target (Option.get location))
                in
                match Codemode_fetch.validate_redirect ~from:target next with
                | Error message ->
                    Error (diagnostic "ExecutionFailure" message)
                | Ok next -> (
                    match check ~url:next ~redirected_from:target with
                    | Error message ->
                        Error (diagnostic "ExecutionFailure" message)
                    | Ok () ->
                        let method_, to_get =
                          Codemode_fetch.redirected_method ~status ~method_
                        in
                        let headers =
                          let headers =
                            if to_get then
                              List.filter
                                (fun (name, _) ->
                                  not
                                    (List.mem (String.lowercase_ascii name)
                                       [
                                         "content-type";
                                         "content-length";
                                         "content-encoding";
                                         "content-language";
                                         "content-location";
                                       ]))
                                headers
                            else headers
                          in
                          if
                            Codemode_fetch.origin_of target
                            <> Codemode_fetch.origin_of next
                          then
                            List.filter
                              (fun (name, _) ->
                                not
                                  (List.mem (String.lowercase_ascii name)
                                     [
                                       "authorization";
                                       "cookie";
                                       "proxy-authorization";
                                     ]))
                              headers
                          else headers
                        in
                        loop ~redirects:(redirects + 1) ~target:next
                          ~method_ ~headers
                          ~body:(if to_get then None else body))
            end)
  in
  loop ~redirects:0 ~target:url ~method_ ~headers ~body

(* StreamingResponse body operations. A body is single-consume:
   fetch_read takes chunks until done, fetch_text/fetch_json
   collect the rest (only before any read), fetch_cancel drops
   it. The 30s deadline covers reads, not just the head. *)
let fetch_handle_of host args =
  match args with
  | [ Message.String handle ] -> Hashtbl.find_opt host.fetch_handles handle
  | _ -> None

let fetch_settle_handle handle =
  match handle.settle with
  | None -> ()
  | Some settle ->
      handle.settle <- None;
      let body = Buffer.contents handle.collected in
      let fields =
        match handle.head_json with
        | Message.Object fields ->
            List.filter (fun (name, _) -> name <> "__handle") fields
            @ [ ("body", Message.String body) ]
        | other -> [ ("body", Message.String body); ("head", other) ]
      in
      settle (Message.Object fields)

let fetch_finish handle =
  if not handle.done_ then begin
    handle.done_ <- true;
    (match handle.spawned with
     | Some spawned ->
         handle.spawned <- None;
         ignore (Http_engine.finish_stream spawned)
     | None -> ());
    fetch_settle_handle handle
  end

let fetch_abort handle =
  if not handle.done_ then begin
    handle.done_ <- true;
    handle.prefix <- "";
    (match handle.spawned with
     | Some spawned ->
         handle.spawned <- None;
         Http_engine.abort_stream spawned
     | None -> ());
    fetch_settle_handle handle
  end

let fetch_read_chunk host args =
  match fetch_handle_of host args with
  | None -> Error "fetch response body is no longer available"
  | Some handle ->
      if handle.done_ then
        Ok
          (Message.Object
             [ ("done", Message.Bool true); ("value", Message.String "") ])
      else if handle.prefix <> "" then begin
        let value = handle.prefix in
        handle.prefix <- "";
        handle.read_any <- true;
        Buffer.add_string handle.collected value;
        Ok
          (Message.Object
             [ ("done", Message.Bool false); ("value", Message.String value) ])
      end
      else
        match handle.spawned with
        | None ->
            fetch_finish handle;
            Ok
              (Message.Object
                 [
                   ("done", Message.Bool true);
                   ("value", Message.String "");
                 ])
        | Some spawned -> (
            match
              Http_engine.read_chunk ~deadline:handle.deadline spawned
            with
            | Error Http_engine.Timeout ->
                fetch_abort handle;
                Error
                  (Printf.sprintf "fetch timed out after %dms"
                     Codemode_fetch.timeout_ms)
            | Error (Http_engine.Eof_without_head _) ->
                fetch_finish handle;
                Ok
                  (Message.Object
                     [
                       ("done", Message.Bool true);
                       ("value", Message.String "");
                     ])
            | Ok None ->
                fetch_finish handle;
                Ok
                  (Message.Object
                     [
                       ("done", Message.Bool true);
                       ("value", Message.String "");
                     ])
            | Ok (Some value) ->
                handle.read_any <- true;
                Buffer.add_string handle.collected value;
                Ok
                  (Message.Object
                     [
                       ("done", Message.Bool false);
                       ("value", Message.String value);
                     ]))

let fetch_collect host args =
  match fetch_handle_of host args with
  | None -> Error "fetch response body is no longer available"
  | Some handle ->
      if handle.read_any && not handle.done_ then
        Error "Body is disturbed or locked"
      else if handle.done_ then
        Ok (Message.String (Buffer.contents handle.collected))
      else begin
        let cap = 64 * 1024 * 1024 in
        let rec loop () =
          if Buffer.length handle.collected > cap then begin
            fetch_abort handle;
            Error "fetch response body exceeded the 64MiB limit"
          end
          else
            match
              fetch_read_chunk host
                [ Message.String
                    (match args with
                     | [ Message.String handle ] -> handle
                     | _ -> "") ]
            with
            | Error _ as error -> error
            | Ok (Message.Object fields) -> (
                match List.assoc_opt "done" fields with
                | Some (Message.Bool true) ->
                    Ok (Message.String (Buffer.contents handle.collected))
                | _ -> loop ())
            | Ok _ -> loop ()
        in
        (* read_any was just set by the first chunk; collect owns
           the body from here. *)
        loop ()
      end

let fetch_body_op host op args =
  match op with
  | "fetch_read" -> fetch_read_chunk host args
  | "fetch_text" -> fetch_collect host args
  | "fetch_json" -> (
      match fetch_collect host args with
      | Error _ as error -> error
      | Ok (Message.String text) -> (
          match Json.parse text with
          | Ok json -> Ok (message_of_json json)
          | Error e -> Error e.Json.message)
      | Ok other -> Ok other)
  | "fetch_cancel" -> (
      match fetch_handle_of host args with
      | None -> Ok Message.Null
      | Some handle ->
          fetch_abort handle;
          Ok Message.Null)
  | _ -> Error ("unknown fetch operation " ^ op)

(* Register a synthetic live body (journal replay / opencode api):
   reads serve [body] as one chunk, then done. *)
let fetch_register_synthetic host json body =
  host.fetch_counter <- host.fetch_counter + 1;
  let handle_id = Printf.sprintf "fetch-%d" host.fetch_counter in
  let json =
    match json with
    | Message.Object fields ->
        Message.Object
          (List.filter
             (fun (name, _) -> name <> "__handle" && name <> "body")
             fields
          @ [ ("__handle", Message.String handle_id) ])
    | other -> other
  in
  Hashtbl.replace host.fetch_handles handle_id
    {
      spawned = None;
      prefix = body;
      deadline = Unix.gettimeofday () +. 3600.0;
      done_ = false;
      read_any = false;
      collected = Buffer.create 256;
      settle = None;
      head_json = json;
    };
  json
(* Bun.* argument -> bun_call params. *)
let bun_params method_name args =
  match args with
  | [ Message.String path ] -> Message.Object [ ("path", Message.String path) ]
  | [ Message.Object fields ] -> Message.Object fields
  | [ Message.Null ] -> Message.Object []
  | _ -> Message.Object [ ("path", Message.String "") ]
  |> fun params ->
  if method_name = "bun_glob" && field_of params "cwd" = None then
    match params with
    | Message.Object fields ->
        Message.Object
          (fields
          @ [
              ( "cwd",
                Option.value (field_of params "path")
                  ~default:(Message.String ".") );
            ])
    | other -> other
  else params

let agents_unavailable =
  Error "agent() and llm() are not available in this session."

(* Direct (non-journaled) extension call for the execute path. *)
let direct_host_call host method_name args =
  let diag_result :
      (Message.json, diagnostic) result -> (Message.json, string) result =
    function
    | Ok json -> Ok json
    | Error d -> Error d.message
  in
  match method_name with
  | "fetch" -> (
      match fetch_init args with
      | Error message -> Error message
      | Ok (url, method_, headers, body, redirect) -> (
          let url = Codemode_fetch.strip_fragment url in
          if String.length url >= 11 && String.sub url 0 11 = "opencode://" then
            match Codemode.api_path url with
            | Error message -> Error message
            | Ok path -> (
                let authorized =
                  match host.api_authorize with
                  | None -> Ok ()
                  | Some authorize -> authorize ~url ~method_ ~path
                in
                match authorized with
                | Error message -> Error message
                | Ok () -> (
                    match host.api with
                    | None -> Error Codemode.api_unavailable_message
                    | Some api -> (
                        match
                          api
                            {
                              api_method = method_;
                              api_path = path;
                              api_headers = headers;
                              api_body =
                                (if method_ = "GET" || method_ = "HEAD"
                                 then None
                                 else body);
                            }
                        with
                        | Ok response ->
                            Ok
                              (fetch_register_synthetic host
                                 (fetch_response_json
                                    ~reason:response.api_status_text
                                    ~status:response.api_status
                                    ~headers:response.api_response_headers
                                    ~url ~redirected:false ~body:None ())
                                 response.api_response_body)
                        | Error d -> Error d.message)))
          else
            match Codemode_fetch.validate_initial url with
            | Error message -> Error message
            | Ok url -> (
                let authorized =
                  match host.fetch_authorize with
                  | Some authorize ->
                      authorize ~url ~save:(Permission.site url)
                  | None -> Ok ()
                in
                match authorized with
                | Error message -> Error message
                | Ok () ->
                    diag_result
                      (perform_fetch host
                         ~check:(fun ~url ~redirected_from ->
                           match host.fetch_assert_not_denied with
                           | Some assert_not_denied ->
                               assert_not_denied ~url ~redirected_from
                           | None -> Ok ())
                         ~url ~method_ ~headers ~body ~redirect))))
  | ("fetch_read" | "fetch_text" | "fetch_json" | "fetch_cancel") as op ->
      fetch_body_op host op args
  | ("agent" | "llm" | "agent_start") as kind -> (
      match host.handler.agents with
      | None -> agents_unavailable
      | Some agents ->
          if kind = "agent" then agents.agent args
          else if kind = "llm" then agents.llm args
          else agents.agent_start args)
  | ("worker_ask" | "worker_jobs" | "worker_stop" | "worker_close") as kind
    -> (
      match host.handler.agents with
      | None -> agents_unavailable
      | Some agents ->
          let op = String.sub kind 7 (String.length kind - 7) in
          agents.worker op args)
  | _ when String.length method_name > 4 && String.sub method_name 0 4 = "bun_"
    ->
      diag_result (bun_call host method_name (bun_params method_name args))
  | other -> Error ("unknown extension global " ^ other)

(* Run an OCaml tool-call program in-process (execute path). Same
   handler, catalog, limits and call records as before; no Bun/Node
   process is spawned. *)
let execute_ocaml host ~session_id ~mode parsed =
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
      extensions = Codemode.run_extensions mode;
      host_call = direct_host_call host;
      bindings =
        host.seed_bindings
        @ (if mode.repl then repl_get host ~session_id else []);
      directory = host.directory;
    }
  in
  host.calls <- [];
  match
    with_collector host.diffs (fun () ->
        Codemode_ocaml.run_with_bindings ctx parsed.Codemode.code)
  with
  | Ok value, made ->
      if mode.repl then repl_put host ~session_id made;
      let value, logs, truncated =
        truncate_output host.limits value !logs
      in
      host.calls <- !calls;
      Success
        { value; warnings = []; logs; truncated; tool_calls = !calls }
  | Error message, made ->
      if mode.repl && made <> [] then repl_put host ~session_id made;
      host.calls <- !calls;
      Failure
        {
          error = diagnostic "ExecutionFailure" message;
          logs = !logs;
          truncated = false;
          tool_calls = !calls;
        }

(* Run an OCaml program through the journal (program/suspend/resume
   path): tool/search calls are admitted, limited, hooked and
   settled exactly as host calls were, so a suspended run resumes
   by replay (settled calls return recorded outcomes, queued
   idempotent calls rerun with the same key, started durable calls
   reconnect through wait(data)). [timeout_ms] is the remaining
   active-time budget; it is checked before each host call (a pure
   OCaml computation cannot be preempted in-process). *)
let execute_ocaml_journaled host run ~session_id ~mode ~timeout_ms parsed =
  let logs = ref [] in
  let last_diagnostic = ref None in
  let mutex = Mutex.create () in
  let started = Unix.gettimeofday () in
  let call_entry method_name params =
    let timed_out =
      match timeout_ms with
      | Some budget
        when Unix.gettimeofday () -. started
             > float_of_int budget /. 1000. ->
          Some
            (diagnostic "TimeoutExceeded"
               (match host.limits.timeout_ms with
               | Some total ->
                   Printf.sprintf "Code Mode execution timed out after %dms."
                     total
               | None -> "Code Mode execution timed out."))
      | _ -> None
    in
    match timed_out with
    | Some d ->
        Mutex.lock mutex;
        last_diagnostic := Some d;
        Mutex.unlock mutex;
        (None, Error d)
    | None ->
        let entry = admit host run method_name params in
        let outcome =
          if over_limit host run entry then
            Error
              (diagnostic "ToolCallLimitExceeded"
                 (Printf.sprintf "Tool call limit of %d exceeded."
                    (Option.value host.limits.max_tool_calls ~default:0)))
          else reverse_call host run entry method_name params
        in
        (match outcome with
        | Error d ->
            Mutex.lock mutex;
            last_diagnostic := Some d;
            Mutex.unlock mutex
        | Ok _ -> ());
        (Some entry, outcome)
  in
  let call method_name params = snd (call_entry method_name params) in
  (* Extension globals through the journal: fetch is admitted at
     fetch_begin (permission + api), the request runs here, and
     fetch_end settles the entry with the final response so a
     suspend/resume replays it instead of refetching. *)
  let host_call method_name args =
    let diag_result :
        (Message.json, diagnostic) result -> (Message.json, string) result =
      function
      | Ok json -> Ok json
      | Error d -> Error d.message
    in
    match method_name with
    | "fetch" -> (
        match fetch_init args with
        | Error message -> Error message
        | Ok (url, method_, headers, body, redirect) -> (
            let params =
              Message.Object
                [
                  ("url", Message.String url);
                  ("method", Message.String method_);
                  ( "headers",
                    Message.Array
                      (List.map
                         (fun (name, value) ->
                           Message.Array
                             [ Message.String name; Message.String value ])
                         headers) );
                  ( "body",
                    match body with
                    | Some body -> Message.String body
                    | None -> Message.Null );
                  ("redirect", Message.String redirect);
                  ("args", Message.Array args);
                ]
            in
            match call_entry "fetch_begin" params with
            | _, Error d -> Error d.message
            | _, Ok (Message.Object fields)
              when List.mem_assoc "api" fields -> (
                match List.assoc_opt "api" fields with
                | Some (Message.Object api) ->
                    let get name = List.assoc_opt name api in
                    Ok
                      (fetch_register_synthetic host
                         (fetch_response_json
                            ~reason:
                              (match get "statusText" with
                               | Some (Message.String t) -> t
                               | _ -> "")
                            ~status:
                              (match get "status" with
                               | Some (Message.Int n) -> n
                               | _ -> 0)
                            ~headers:
                              (match get "headers" with
                               | Some (Message.Array pairs) ->
                                   List.filter_map
                                     (function
                                       | Message.Array
                                           [ Message.String n;
                                             Message.String v ] ->
                                           Some (n, v)
                                       | _ -> None)
                                     pairs
                               | _ -> [])
                            ~url ~redirected:false ~body:None ())
                         (match get "body" with
                          | Some (Message.String b) -> b
                          | _ -> ""))
                | _ -> Error "fetch: malformed api response")
            | _, Ok (Message.Object fields)
              when List.mem_assoc "replayed" fields -> (
                match List.assoc_opt "replayed" fields with
                | Some (Message.Object final_fields as final) ->
                    let body =
                      match List.assoc_opt "body" final_fields with
                      | Some (Message.String b) -> b
                      | _ -> ""
                    in
                    Ok (fetch_register_synthetic host final body)
                | Some final -> Ok final
                | None -> Error "fetch: malformed replay")
            | Some entry, Ok _ ->
                let outcome =
                  perform_fetch host
                    (* fetch.ts: redirect checks happen inside the
                       one fetch host call; they must not consume
                       journal seqs (resume would misalign). *)
                    ~check:(fun ~url ~redirected_from ->
                      match host.fetch_assert_not_denied with
                      | Some assert_not_denied ->
                          assert_not_denied ~url ~redirected_from
                      | None -> Ok ())
                    ~url:(Codemode_fetch.strip_fragment url) ~method_
                    ~headers ~body ~redirect
                in
                (match outcome with
                 | Ok (Message.Object fields) -> (
                     match List.assoc_opt "__handle" fields with
                     | Some (Message.String handle_id) -> (
                         match
                           Hashtbl.find_opt host.fetch_handles handle_id
                         with
                         | Some handle ->
                             (* Entry settles when the live body ends
                                (EOF/cancel/text), with the collected
                                body, so resume replays it. Until
                                then a POST stays Running_blocking
                                (suspend refused, as the original
                                refuses suspend with a live body)
                                and a GET stays idempotent. *)
                             handle.settle <-
                               Some
                                 (fun final ->
                                   settle host run entry (Ok final))
                         | None -> settle host run entry outcome)
                     | _ -> settle host run entry outcome)
                 | _ -> settle host run entry outcome);
                diag_result outcome
            | None, Ok _ -> Error "fetch: not admitted"))
    | ("fetch_read" | "fetch_text" | "fetch_json" | "fetch_cancel") as op ->
        fetch_body_op host op args
    | ("agent" | "llm" | "agent_start") as kind ->
        diag_result
          (call kind (Message.Object [ ("args", Message.Array args) ]))
    | ("worker_ask" | "worker_jobs" | "worker_stop" | "worker_close") as kind
      ->
        let op = String.sub kind 7 (String.length kind - 7) in
        let id, rest =
          match args with
          | Message.String id :: rest -> (id, rest)
          | _ -> ("", args)
        in
        diag_result
          (call "worker"
             (Message.Object
                [
                  ("op", Message.String op);
                  ("id", Message.String id);
                  ("args", Message.Array rest);
                ]))
    | _ when
        String.length method_name > 4
        && String.sub method_name 0 4 = "bun_" ->
        diag_result (call method_name (bun_params method_name args))
    | other -> Error ("unknown extension global " ^ other)
  in
  let ctx : Codemode_ocaml.context =
    {
      call_tool =
        (fun path input ->
          match
            call "tool"
              (Message.Object
                 [ ("path", Message.String path); ("input", input) ])
          with
          | Ok json -> Ok json
          | Error d -> Error d.message);
      search =
        (fun input ->
          match call "search" (Message.Object [ ("input", input) ]) with
          | Ok json -> json
          | Error d -> raise (Codemode_ocaml.Eval_error d.message));
      inputs =
        (match parsed.Codemode.inputs with Some pairs -> pairs | None -> []);
      session_id;
      log =
        (fun message ->
          Mutex.lock mutex;
          logs := !logs @ [ message ];
          Mutex.unlock mutex);
      extensions = Codemode.run_extensions mode;
      host_call;
      bindings =
        host.seed_bindings
        @ (if mode.repl then repl_get host ~session_id else []);
      directory = host.directory;
    }
  in
  match
    with_collector host.diffs (fun () ->
        Codemode_ocaml.run_with_bindings ctx parsed.Codemode.code)
  with
  | Ok value, made ->
      if mode.repl then repl_put host ~session_id made;
      let value, logs, truncated = truncate_output host.limits value !logs in
      host.calls <- calls_of_run run;
      Success
        { value; warnings = []; logs; truncated; tool_calls = host.calls }
  | Error message, made ->
      if mode.repl && made <> [] then repl_put host ~session_id made;
      host.calls <- calls_of_run run;
      let error =
        match !last_diagnostic with
        | Some d when d.message = message -> d
        | _ -> diagnostic "ExecutionFailure" message
      in
      Failure { error; logs = !logs; truncated = false; tool_calls = host.calls }

let execute host ~session_id ?(mode = Codemode.plain_mode) ?bindings ?diffs
    code =
  host.seed_bindings <-
    (match bindings with
     | Some (Message.Object fields) ->
         List.map (fun (name, json) -> (name, Codemode_ocaml.Json json)) fields
     | _ -> []);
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
      execute_ocaml host ~session_id ~mode parsed
  | Ok _parsed -> js_migration_failure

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
  (* Permission gates + repl store of the owning host, carried
     into the program's spawned host (fetch/bun authorization and
     repl persistence must not reset per program). *)
  fetch_authorize :
    (url:string -> save:string list -> (unit, string) result) option;
  fetch_assert_not_denied :
    (url:string -> redirected_from:string -> (unit, string) result) option;
  api_authorize :
    (url:string ->
    method_:string ->
    path:string ->
    (unit, string) result)
    option;
  file_authorize :
    (action:string -> path:string -> (unit, string) result) option;
  repl_store :
    (string, (string * Codemode_ocaml.value) list) Hashtbl.t option;
  repl_mutex : Mutex.t option;
  directory : string;
  repl_db : Sqlite_store.t option;
  resume_state : suspended_state option;
  mutex : Mutex.t;
  cond : Condition.t;
  mutable status : program_status;
  mutable interrupt_requested : bool;
}

let make_program ~entries ~handler ?api ?(mode = Codemode.plain_mode)
    ?(session_id = "") ?run_id ?(limits = no_limits) ?bindings
    ?(hooks = no_hooks) ?(snapshot_hooks = []) ?agent_durable
    ?fetch_authorize ?fetch_assert_not_denied ?api_authorize ?file_authorize
    ?repl_store ?repl_mutex ?(directory = "") ?repl_db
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
    fetch_authorize;
    fetch_assert_not_denied;
    api_authorize;
    file_authorize;
    repl_store;
    repl_mutex;
    directory;
    repl_db;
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
    ?(snapshot_hooks = []) ?agent_durable ?fetch_authorize
    ?fetch_assert_not_denied ?api_authorize ?file_authorize ?repl_store
    ?repl_mutex ?(directory = "") ?repl_db (state : suspended_state) =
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
    fetch_authorize;
    fetch_assert_not_denied;
    api_authorize;
    file_authorize;
    repl_store;
    repl_mutex;
    directory;
    repl_db;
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
  | Ok parsed when codemode_language parsed.Codemode.code = `Js ->
      finish_program program (Ok (Completed js_migration_failure))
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
      host.fetch_authorize <- program.fetch_authorize;
      host.fetch_assert_not_denied <- program.fetch_assert_not_denied;
      host.api_authorize <- program.api_authorize;
      host.file_authorize <- program.file_authorize;
      (match program.repl_store with
      | Some store -> host.repl_bindings <- store
      | None -> ());
      (match program.repl_mutex with
      | Some mutex -> host.repl_mutex <- mutex
      | None -> ());
      host.directory <- program.directory;
      host.repl_db <- program.repl_db;
      host.repl_agents <- program.mode.agents;
      host.seed_bindings <-
        (match program.bindings with
         | Some (Message.Object fields) ->
             List.map
               (fun (name, json) -> (name, Codemode_ocaml.Json json))
               fields
         | _ -> []);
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
        host.current_run <- None;
        finish_program program (Ok Interrupted))
      else
        let remaining_ms =
          match limits.timeout_ms with
          | Some t -> Some (max 1 (t - active_ms))
          | None -> None
        in
        (* The OCaml evaluator runs on its own thread: suspend and
           interrupt finish the program (waking this waiter) without
           killing a thread, which OCaml cannot do. The detached
           execution thread then stops at its next host call
           (run.detached), and its late finish is discarded because
           the program already Ended. *)
        ignore
          (Thread.create
             (fun () ->
               let outcome =
                 try
                   execute_ocaml_journaled host run
                     ~session_id:program.session_id ~mode:program.mode
                     ~timeout_ms:remaining_ms parsed
                 with exn ->
                   Failure
                     {
                       error =
                         diagnostic "ExecutionFailure"
                           (Printexc.to_string exn);
                       logs = [];
                       truncated = false;
                       tool_calls = calls_of_run run;
                     }
               in
               Mutex.lock program.mutex;
               let ended =
                 match program.status with Ended _ -> true | _ -> false
               in
               Mutex.unlock program.mutex;
               if not ended then (
                 (* Unfinished work is interrupted when the program
                    ends; started durable work is cancelled. *)
                 cancel_started host run;
                 host.current_run <- None;
                 ignore
                   (finish_program program (Ok (Completed outcome)))))
             ());
        Mutex.lock program.mutex;
        while
          (match program.status with Ended _ -> false | _ -> true)
        do
          Condition.wait program.cond program.mutex
        done;
        let result =
          match program.status with
          | Ended result -> result
          | Not_started | Running _ -> assert false
        in
        Mutex.unlock program.mutex;
        result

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
    bindings =
      (if program.mode.repl then
         Some
           (Message.Object
              (List.map
                 (fun (name, value) -> (name, binding_to_json value))
                 (repl_get host ~session_id:program.session_id)))
       else program.bindings);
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
              (* fetch.ts: a live StreamingResponse body is host
                 state a snapshot cannot keep; suspend is refused
                 while it can still deliver data. A GET still in
                 flight (no head yet, no handle) stays idempotent
                 and is resent on resume. *)
              @ (if
                   Hashtbl.fold
                     (fun _ handle acc ->
                       acc
                       || (handle.settle <> None && not handle.done_))
                     host.fetch_handles false
                 then [ ("fetch", "fetch") ]
                 else [])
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
              (* No host process to kill: the detached execution
                 thread stops at its next host call. *)
              let result =
                finish_program program (Ok (Suspended state))
              in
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
      (* Wake the run waiter; the detached execution thread stops
         at its next host call and its late finish is discarded. *)
      ignore (finish_program program (Ok Interrupted))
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

(* Repl bindings snapshot: data bindings serialize as JSON;
   closure/builtin bindings become LostNative placeholders (the
   original saves functions the same way), restored as a marker
   object that errors when called through json_of_value paths. *)
let snapshot host ~session_id =
  {
    session_id;
    bindings =
      Message.Object
        (List.map
           (fun (name, value) -> (name, binding_to_json value))
           (repl_get host ~session_id));
    blobs = Message.Object [];
  }

let snapshot_to_json snap =
  Message.Object
    ([ ("sessionID", Message.String snap.session_id); ("bindings", snap.bindings) ]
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

let restore (host : host) ?mode:_ snap =
  match snap.bindings with
  | Message.Object fields ->
      let bindings =
        List.map
          (fun (name, json) ->
            ( name,
              match json with
              | Message.Object [ ("$lostNative", Message.Bool true) ] ->
                  Codemode_ocaml.Builtin "lostNative"
              | json -> Codemode_ocaml.Json json ))
          fields
      in
      let epoch = repl_epoch snap.session_id in
      if repl_epoch snap.session_id = epoch then begin
        Mutex.lock host.repl_mutex;
        Hashtbl.replace host.repl_bindings snap.session_id bindings;
        Mutex.unlock host.repl_mutex;
        repl_commit host ~session_id:snap.session_id bindings
      end
  | _ -> ()

let bindings host ~session_id =
  List.map
    (fun (name, value) -> (name, binding_to_json value))
    (repl_get host ~session_id)

let session_bindings_info host ~session_id =
  List.map
    (fun (name, value) ->
      {
        binding_name = name;
        binding_kind =
          (match value with
          | Codemode_ocaml.Json _ -> "data"
          | Codemode_ocaml.Closure _ | Codemode_ocaml.Builtin _
          | Codemode_ocaml.Response _ ->
              "lostNative");
        binding_bytes =
          String.length (Codemode.json_compact (binding_to_json value));
      })
    (repl_get host ~session_id)

type trim_group = { trim_name : string; trim_bytes : int }

type trim_result = {
  unloaded : trim_group list;
  skipped : trim_group list;
  reloads : int;
}

let session_trim _host ~session_id:_ ?all:_ () =
  { unloaded = []; skipped = []; reloads = 0 }

let drop_session (host : host) ~session_id =
  Mutex.lock host.repl_mutex;
  Hashtbl.remove host.repl_bindings session_id;
  Mutex.unlock host.repl_mutex;
  repl_delete_row host ~session_id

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

   A background script runs on its own host in a thread,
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
  (* job/list.ts: only backgrounded jobs are listed; a foreground
     execute that settles inline is consumed, never listed. *)
  mutable backgrounded : bool;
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

(* job.ts Event.Updated (experimental.job.updated): the host
   publishes the listed shape when a background job starts, moves
   to the background, or ends (settle/cancel). Foreground create
   does not publish; its settle does. *)
type job_event = {
  id : string;
  session_id : string;
  status : string;
  started_at : float;
  completed_at : float option;
}

let updated_handler : (job_event -> unit) option ref = ref None
let set_updated_handler handler = updated_handler := Some handler

let notify_updated (job : job) =
  match !updated_handler with
  | None -> ()
  | Some handler ->
      (try
         handler
           {
             id = job.id;
             session_id = job.session_id;
             status = job.status;
             started_at = job.started_at;
             completed_at = job.completed_at;
           }
       with _ -> ())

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

let start_job (host : host) ~session_id ?(mode = Codemode.plain_mode) ?diffs
    ?(background = false) code =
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
      backgrounded = background;
      diffs = Option.value diffs ~default:(make_diff_collector ());
    }
  in
  Mutex.lock jobs_mutex;
  Hashtbl.replace jobs id job;
  Mutex.unlock jobs_mutex;
  if background then notify_updated job;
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
                spawn ~entries:host.entries
                  ~handler:host.handler ~limits:host.limits ?api:host.api ()
              in
              clone.repl_bindings <- host.repl_bindings;
              clone.repl_mutex <- host.repl_mutex;
              clone.repl_db <- host.repl_db;
              clone.repl_agents <- host.repl_agents;
              clone.directory <- host.directory;
              clone.repl_message_id <- host.repl_message_id;
              clone.fetch_authorize <- host.fetch_authorize;
              clone.fetch_assert_not_denied <- host.fetch_assert_not_denied;
              clone.api_authorize <- host.api_authorize;
              clone.file_authorize <- host.file_authorize;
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
                  ?fetch_authorize:host.fetch_authorize
                  ?fetch_assert_not_denied:host.fetch_assert_not_denied
                  ?api_authorize:host.api_authorize
                  ?file_authorize:host.file_authorize
                  ~repl_store:host.repl_bindings ~repl_mutex:host.repl_mutex
                  ~directory:host.directory
                  ?repl_db:host.repl_db ~snapshot_hooks:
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
        (match outcome with
        | Some _ when not job.cancelled -> notify_updated job
        | _ -> ());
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
  List.sort (fun (a : job_info) b -> compare a.started_at b.started_at) running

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
  List.sort (fun (a : job_info) b -> compare a.started_at b.started_at) running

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
  List.sort (fun (a : job_snapshot) b -> compare a.started_at b.started_at) snapshots

(* job.list: every listed (backgrounded, unconsumed) job across
   sessions, oldest first. Suspended jobs keep only their resume
   snapshot; claimed jobs were consumed inline. *)
let all_job_snapshots () =
  Mutex.lock jobs_mutex;
  let snapshots =
    Hashtbl.fold
      (fun _ (job : job) acc ->
        if job.backgrounded && not job.claimed && job.status <> "suspended"
        then
          {
            id = job.id;
            session_id = job.session_id;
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
  List.sort (fun (a : job_snapshot) b -> compare a.started_at b.started_at) snapshots

(* Quiet cancel (Job.cancel quiet): a running job settles as
   cancelled and sends no notice; false when already settled or
   claimed (its result still follows). *)
let cancel_job id =
  Mutex.lock jobs_mutex;
  let cancelled_job =
    match Hashtbl.find_opt jobs id with
    | Some job when job.status = "running" && not job.claimed ->
        job.cancelled <- true;
        job.status <- "cancelled";
        job.completed_at <- Some (Unix.gettimeofday ());
        Some job
    | _ -> None
  in
  Mutex.unlock jobs_mutex;
  Option.iter notify_updated cancelled_job;
  Option.is_some cancelled_job

(* revert.ts stage / session delete: quiet-cancel every running
   background job of the session. The worker thread cannot be
   killed, but its repl commit is discarded by the epoch bump
   that follows (repl_forget), and no notice is delivered. *)
let cancel_session_jobs session_id =
  Mutex.lock jobs_mutex;
  let cancelled = ref [] in
  Hashtbl.iter
    (fun _ (job : job) ->
      if job.session_id = session_id && job.status = "running" then begin
        job.cancelled <- true;
        job.status <- "cancelled";
        job.completed_at <- Some (Unix.gettimeofday ());
        cancelled := job :: !cancelled
      end)
    jobs;
  Mutex.unlock jobs_mutex;
  List.iter notify_updated !cancelled

(* Blocks until the job settles (or timeout_ms passes) *)
let wait_job ?timeout_ms ?background_flag id =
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
          match background_flag with Some flag -> !flag | None -> false
        then None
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
      Codemode.execute_description_with_agents ~agents:mode.agents
        ~full:mode.full
        ~repl:mode.repl ~wait;
    codemode_description = None;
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
                       "OCaml to run in the Code Mode runtime (confined OCaml subset; tool calls look like tools.ns.tool_name { field = value })." );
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
(* JSON-schema property surgery for the shell Code Mode variants. *)
let schema_properties schema =
  match schema with
  | Message.Object fields -> (
      match List.assoc_opt "properties" fields with
      | Some (Message.Object properties) -> properties
      | _ -> [])
  | _ -> []

let schema_with_properties schema properties =
  match schema with
  | Message.Object fields ->
      Message.Object
        (List.map
           (fun (key, value) ->
             if key = "properties" then (key, Message.Object properties)
             else (key, value))
           fields)
  | other -> other

let registry_entries ?(mode = Codemode.plain_mode) ?(input_schemas = [])
    ?(output_schemas = []) ?(gates = Tool_namespace.all_gates)
    ?artifact_description ?(image = false) ?(video = false)
    ?(machines = false) ?(decision = false) ?(hidden = [])
    ?(denied_actions = []) ?(extra_entries = [])
    ?(subagent_join = false) ?(codemode_shell_timeout = false) ?shell_name
    ?(local = true) ?(local_id = true) () =
  (* shell.ts Code Mode registration: input drops background (and
     timeout unless codemode_shell_timeout, which re-describes it);
     persistent joins under subagent_join; output drops
     shellID/pid unless persistent can background it. *)
  let shell_input schema =
    let properties =
      schema_properties schema
      |> List.filter (fun (name, _) ->
             name <> "background"
             && (codemode_shell_timeout || name <> "timeout")
             && name <> "persistent")
      |> List.map (fun (name, value) ->
             if name = "timeout" then
               ( name,
                 Message.Object
                   [
                     ("type", Message.String "integer");
                     ("minimum", Message.Int 0);
                     ( "description",
                       Message.String
                         (Printf.sprintf
                            "Stops the command and throws after this many milliseconds (default %d, max %d)."
                            Tool_bash.codemode_timeout_ms
                            Tool_bash.codemode_max_timeout_ms) );
                   ] )
             else (name, value))
    in
    let properties =
      if subagent_join then
        properties
        @ [
            ( "persistent",
              Message.Object
                [
                  ("type", Message.String "boolean");
                  ( "description",
                    Message.String Tool_bash.persistent_marker );
                ] );
          ]
      else properties
    in
    schema_with_properties schema properties
  in
  let shell_output schema =
    if subagent_join then schema
    else
      schema_with_properties schema
        (List.filter
           (fun (name, _) -> name <> "shellID" && name <> "pid")
           (schema_properties schema))
  in
  (* tool.ts snapshot: hidden tools and whole-tool permission-denied
     actions never enter the Code Mode inventory, so they appear in
     neither the catalog instructions nor the runtime search. *)
  (List.filter
    (fun (d : Tool_loop.definition) ->
      (not (List.mem d.name hidden))
      && (not (List.mem d.permission_action denied_actions))
      &&
      (match d.codemode with
      | Tool_loop.Direct -> false
      | Tool_loop.Codemode -> true
      | Tool_loop.Full_codemode -> mode.full)
      && (d.name <> "generate_image" || image)
      && (d.name <> "generate_video" || video)
      && (d.name <> "cd" || machines)
      && (d.name <> "classify" || decision)
      &&
      match Tool_namespace.find_effective d.name with
      | Some definition ->
          Tool_namespace.enabled ~local ~local_id gates definition
      | None -> true)
    Tool_loop.registry
  |> List.map
    (fun (d : Tool_loop.definition) ->
      entry ~path:(Tool_loop.qualified_path d)
        ~description:
          (if d.name = "shell" then
             Tool_bash.codemode_description
               ~shell:
                 (Option.value shell_name
                    ~default:
                      (Shell_select.name (Tool_bash.select_shell ())))
               ~timeout:codemode_shell_timeout
               ~persistent:subagent_join ()
           else if d.name = "opencode_artifact_create" then
             Option.value artifact_description ~default:d.description
           else Option.value d.codemode_description ~default:d.description)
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
        ?input_schema:
          (Option.map
             (fun schema ->
               if d.name = "shell" then shell_input schema else schema)
             (List.assoc_opt d.name input_schemas))
        ?output_schema:
          (Option.map
             (fun schema ->
               if d.name = "shell" then shell_output schema else schema)
             (List.assoc_opt d.name output_schemas))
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
    ?(codemode_timeout = false) ?(subagent_join = false)
    ?(automation = false) ?shell ?max_lines ?max_bytes
    ?(extra_env = []) () : durable_phases =
  let output_json (info : Shell_registry.info) ~running ~background =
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
      if running && background then
        (* backgroundResult: the notice, output streams to file. *)
        ( String.concat "\n"
            ([
               Printf.sprintf
                 "Command moved to the background (shell ID: %s)." info.id;
             ]
            @ (match info.pid with
               | Some pid -> [ Printf.sprintf "PID: %d" pid ]
               | None -> [])
            @ [ Printf.sprintf "Output is streaming to: %s" info.file ]),
          false )
      else if running then (raw, false)
      else
        Tool_bash.truncate_output ?max_lines ?max_bytes
          ~full_output_path:info.file raw
    in
    ( Message.Object
        ((if background then [ ("shellID", Message.String info.id) ]
          else [])
        @ [
            ( "exitCode",
              match info.exit with
              | Some code -> Message.Int code
              | None -> Message.Null );
          ]
        @ (match info.signal with
           | Some signal -> [ ("signal", Message.String signal) ]
           | None -> [])
        @ (match info.killed with
           | Some killed -> [ ("killed", Message.String killed) ]
           | None -> [])
        @ [ ("truncated", Message.Bool truncated) ]
        @ (if truncated || running then
             [ ("fullOutputPath", Message.String info.file) ]
           else [])
        @ (match (background, info.pid) with
           | true, Some pid -> [ ("pid", Message.Int pid) ]
           | _ -> [])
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
    Tool_bash.timed_out_message ~command ~timeout ~output ~full_output_path
      ~capped:codemode_timeout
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
        (* Code Mode has no background parameter: a stray one is
           not honored. Persistent (subagent_join) implies it. *)
        let persistent =
          subagent_join
          && (match field_of input "persistent" with
              | Some (Message.Bool b) -> b
              | _ -> false)
        in
        let background = persistent in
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
        if subagent_join && automation && persistent then
          Error
            (diagnostic "ToolFailure"
               Tool_bash.persistent_automation_error)
        else
        match authorize_all (Tool_bash.permission_requests ~cwd tool_input) with
        | Error message -> Error (diagnostic "ToolFailure" message)
        | Ok () ->
            (* A Code Mode command's timeout stops it; only the
               script's own timeout moves it to the background.
               Persistent shells have no timeout. *)
            let timeout =
              if persistent then 0
              else if codemode_timeout then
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
            if not (Sys.file_exists resolved_workdir) then
              Error
                (diagnostic "ToolFailure"
                   (Printf.sprintf "Working directory does not exist: %s"
                      resolved_workdir))
            else if not (Sys.is_directory resolved_workdir) then
              Error
                (diagnostic "ToolFailure"
                   (Printf.sprintf
                      "Working directory is not a directory: %s"
                      resolved_workdir))
            else
            (match
               Shell_registry.create ?shell
                 ~env:
                   (Tool_bash.shell_environment ?session_id ~extra_env ())
                 registry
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
                       @ (if background then
                            [ ("background", Json.Bool true) ]
                          else [])
                       @
                       if persistent then
                         [ ("persistent", Json.Bool true) ]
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
                       ("persistent", Message.Bool persistent);
                       ("automation", Message.Bool automation);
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
                          ~background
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
            ~hooks:host.hooks ?fetch_authorize:host.fetch_authorize
            ?fetch_assert_not_denied:host.fetch_assert_not_denied
            ?api_authorize:host.api_authorize
            ?file_authorize:host.file_authorize
            ~repl_store:host.repl_bindings ~repl_mutex:host.repl_mutex
                  ~directory:host.directory
                  ?repl_db:host.repl_db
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
        let job =
          start_job host ~session_id ~mode ~diffs:collector ~background:true
            code
        in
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
        let bg_flag =
          Background_jobs.register_blocking ~session_id ~id:job.id
            ~type_:"codemode" ~title:""
        in
        let wait_result =
          wait_job
            ~timeout_ms:(Option.value timeout_ms ~default:block_timeout_ms)
            ~background_flag:bg_flag job.id
        in
        Background_jobs.unregister_blocking job.id;
        (match wait_result with
         | Some outcome ->
             ignore (claim_job job.id);
             settled outcome
         | None ->
             (* job.ts background(): moved to background publishes
                the listed running shape. *)
             Mutex.lock jobs_mutex;
             job.backgrounded <- true;
             Mutex.unlock jobs_mutex;
             notify_updated job;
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
      host.repl_message_id <- context.Tool_loop.message_id;
      (* Left set after dispatch: a backgrounded script's inner
         calls still name this execute call as their parent, and
         direct calls ignore it (codemode gate in the question
         leaf). The next execute dispatch overwrites it. *)
      context.Tool_loop.parent_call_id := Some call.id;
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
          backgrounded = true;
          diffs = restore_diff_collector state.diffs;
        }
      in
      Mutex.lock jobs_mutex;
      Hashtbl.replace jobs job_id job;
      Mutex.unlock jobs_mutex;
      notify_updated job;
      let _thread =
        Thread.create
          (fun () ->
            let program =
              resume_program ~entries:host.entries ~handler:host.handler
                ?api:host.api ~hooks:host.hooks
                ?fetch_authorize:host.fetch_authorize
                ?fetch_assert_not_denied:host.fetch_assert_not_denied
                ?api_authorize:host.api_authorize
                ?file_authorize:host.file_authorize
                ~repl_store:host.repl_bindings ~repl_mutex:host.repl_mutex
                  ~directory:host.directory
                  ?repl_db:host.repl_db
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
            if job.status <> "suspended" then
              job.completed_at <- Some (Unix.gettimeofday ());
            Mutex.unlock jobs_mutex;
            if job.status <> "suspended" then notify_updated job)
          ()
      in
      Some job
