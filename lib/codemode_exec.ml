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
   context with only the Code Mode globals, reverse-calling this
   process over NDJSON for tools/search/agent/llm, the same host
   shape as Plugin_js. Observable semantics (globals, diagnostics,
   result shape, search, limits) follow the original; see the
   section report for confinement gaps. *)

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
}

(* Build an entry; the signature is generated from the input/output
   JSON Schemas (tool-schema describeTool) unless given. *)
let entry ~path ~description ?(signature = "") ?(freeform = false)
    ?parameters ?(namespace_description = []) ?input_schema ?output_schema ()
    =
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
function toolProxy(path) {
  const fn = function (input) { return reverse("tool", { path: path.join("."), input: input === undefined ? {} : input }); };
  return new Proxy(fn, {
    get(_t, prop) {
      if (typeof prop !== "string") return undefined;
      if (prop === "then") return undefined;
      return toolProxy([...path, prop]);
    },
    apply(_t, _this, args) { return fn(args[0]); },
  });
}
function makeContext(opts) {
  const logs = opts.logs;
  const ctx = {
    console: {
      log: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
      info: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
      warn: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
      error: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
    },
    tools: toolProxy([]),
    search: (q) => reverse("search", { input: q === undefined ? {} : q }),
    sessionID: opts.sessionID,
    inputs: opts.inputs || {},
    fetch: async (url, init) => {
      const u = String(url);
      if (u.startsWith("opencode://")) {
        const r = await reverse("api", { url: u, init: init ? { method: init.method, body: typeof init.body === "string" ? init.body : undefined } : {} });
        return new Response(typeof r === "string" ? r : JSON.stringify(r), { status: 200, headers: { "content-type": "application/json" } });
      }
      return fetch(url, init);
    },
    setTimeout: undefined, setInterval: undefined, setImmediate: undefined,
    queueMicrotask: undefined, process: undefined, require: undefined,
    module: undefined, exports: undefined, Buffer: undefined,
  };
  if (opts.agents) {
    ctx.agent = Object.assign(
      (prompt, options) => reverse("agent", { args: [prompt, options || {}] }),
      { start: (options) => reverse("agent_start", { args: [options || {}] }).then(h => ({
          id: h && h.id,
          ask: (message, options) => reverse("worker", { op: "ask", id: h && h.id, args: [message, options || {}] }),
          jobs: () => reverse("worker", { op: "jobs", id: h && h.id, args: [] }),
          stop: () => reverse("worker", { op: "stop", id: h && h.id, args: [] }),
          close: () => reverse("worker", { op: "close", id: h && h.id, args: [] }),
        })) });
    ctx.llm = (prompt, options) => reverse("llm", { args: [prompt, options || {}] });
  }
  if (opts.full) {
    ctx.path = pathMod;
    ctx.Bun = {
      file: (p) => ({ text: async () => fs.readFileSync(p, "utf8"),
                      json: async () => JSON.parse(fs.readFileSync(p, "utf8")),
                      exists: async () => fs.existsSync(p) }),
      write: async (p, data) => { fs.mkdirSync(pathMod.dirname(p), { recursive: true }); fs.writeFileSync(p, String(data)); return String(data).length; },
      Glob: class { constructor(pattern) { this.pattern = pattern; }
        async *scan(dir) { const root = (dir && dir.cwd) || "."; for (const e of fs.readdirSync(root, { recursive: true })) yield String(e); } },
    };
  }
  ctx.globalThis = ctx;
  return vm.createContext(ctx);
}
function transform(code) {
  let src = code;
  if (typeof Bun !== "undefined" && Bun.Transpiler) {
    try { const out = new Bun.Transpiler({ loader: "ts" }).transformSync(src); const text = typeof out === "string" ? out : out && out.code; if (typeof text === "string") src = text; } catch (e) { /* compile reports */ }
  }
  // redeclarable top-level declarations persist on the context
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
  const logs = [];
  let ctx;
  if (params.repl && sessions.has(params.sessionID)) ctx = sessions.get(params.sessionID);
  else { ctx = makeContext({ sessionID: params.sessionID, inputs: params.inputs, agents: params.agents, full: params.full, logs }); if (params.repl) sessions.set(params.sessionID, ctx); }
  ctx.inputs = params.inputs || {};
  ctx.__logs = logs;
  ctx.console = { log: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
                  info: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
                  warn: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
                  error: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")) };
  const wrapped = wrap(params.code);
  if (wrapped.error) return { ok: false, error: diagOf(wrapped.error), logs };
  try {
    const script = new vm.Script("(async () => {\n" + wrapped.src + "\n})()", { filename: "<program>" });
    let value = await script.runInContext(ctx);
    if (value === undefined) value = null;
    JSON.stringify(value);
    return { ok: true, value, logs };
  } catch (e) {
    if (e instanceof TypeError && /circular|BigInt/.test(e.message)) return { ok: false, error: { kind: "InvalidDataValue", message: e.message, suggestions: [] }, logs };
    return { ok: false, error: diagOf(e), logs };
  }
}
function snapshotOf(sessionID) {
  const ctx = sessions.get(sessionID);
  if (!ctx) return { bindings: {} };
  const skip = new Set(["console","tools","search","sessionID","inputs","fetch","agent","llm","path","Bun","globalThis","__logs"]);
  const bindings = {};
  for (const key of Object.keys(ctx)) {
    if (skip.has(key)) continue;
    try { const v = ctx[key]; if (typeof v === "function") continue; JSON.stringify(v); bindings[key] = v; } catch (e) {}
  }
  return { bindings };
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
      const logs = [];
      const ctx = makeContext({ sessionID: msg.params.sessionID, inputs: {}, agents: msg.params.agents, full: msg.params.full, logs });
      Object.assign(ctx, msg.params.bindings || {});
      sessions.set(msg.params.sessionID, ctx);
      result = { ok: true };
    } else if (msg.method === "bindings") result = { names: Object.keys(snapshotOf(msg.params.sessionID).bindings) };
    else if (msg.method === "drop") { sessions.delete(msg.params.sessionID); result = { ok: true }; }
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
process.stdin.on("end", () => process.exit(0));
send({ ready: true });
|host}

(* ---------- subprocess host ---------- *)

type host = {
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  mutable next_id : int;
  mutable buffer : string;
  entries : tool_entry list;
  handler : handler;
  limits : limits;
  mutable calls : tool_call_record list;
  mutable call_count : int;
  api : (string -> (Message.json, diagnostic) result) option;
  runtime : string;
}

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

let send_json host json = write_all host.stdin (Json.to_string json ^ "\n")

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

let spawn ?runtime ~entries ~handler ?(limits = no_limits) ?api () =
  validate_limits limits;
  let runtime =
    match runtime with
    | Some r -> r
    | None -> (
        match find_in_path "bun" with
        | Some _ -> "bun"
        | None -> "node")
  in
  let program =
    match find_in_path runtime with Some p -> p | None -> runtime
  in
  let stdin_read, stdin_write = Unix.pipe () in
  let stdout_read, stdout_write = Unix.pipe () in
  let pid =
    Unix.create_process program [| program; "-e"; host_script |] stdin_read
      stdout_write Unix.stderr
  in
  Unix.close stdin_read;
  Unix.close stdout_write;
  let host =
    {
      pid;
      stdin = stdin_write;
      stdout = stdout_read;
      next_id = 1;
      buffer = "";
      entries;
      handler;
      limits;
      calls = [];
      call_count = 0;
      api;
      runtime;
    }
  in
  (* ready frame *)
  ignore (read_line host ~deadline:(Unix.gettimeofday () +. 10.));
  host

let shutdown host =
  (try Unix.close host.stdin with _ -> ());
  (try Unix.kill host.pid Sys.sigterm with _ -> ());
  (try Unix.close host.stdout with _ -> ());
  try ignore (Unix.waitpid [] host.pid) with _ -> ()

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

let handle_reverse host msg =
  let reverse_id =
    match Json.find "reverseId" msg with
    | Some (Json.Number raw) -> int_of_string raw
    | _ -> 0
  in
  let method_name =
    match Json.find "method" msg with Some (Json.String m) -> m | _ -> ""
  in
  let params =
    match Json.find "params" msg with Some p -> message_of_json p | None -> Message.Null
  in
  let field name =
    match params with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  let outcome =
    match method_name with
    | "tool" ->
        let path =
          match field "path" with Some (Message.String p) -> p | _ -> ""
        in
        let input = Option.value (field "input") ~default:(Message.Object []) in
        host.call_count <- host.call_count + 1;
        (match host.limits.max_tool_calls with
        | Some max when host.call_count > max ->
            host.calls <-
              host.calls @ [ { name = path; status = "error"; input = Some input } ];
            Error
              (diagnostic "ToolCallLimitExceeded"
                 (Printf.sprintf "Tool call limit of %d exceeded." max))
        | _ ->
            if not (List.exists (fun e -> e.path = path) host.entries) then (
              host.calls <-
                host.calls
                @ [ { name = path; status = "error"; input = Some input } ];
              Error (unknown_tool host.entries path))
            else
              let entry = List.find (fun e -> e.path = path) host.entries in
              let input =
                if entry.freeform then
                  match input with
                  | Message.String s -> Message.Object [ ("input", Message.String s) ]
                  | other -> other
                else input
              in
              (match host.handler.call_tool path input with
              | Ok value ->
                  host.calls <-
                    host.calls
                    @ [ { name = path; status = "completed"; input = Some input } ];
                  Ok value
              | Error d ->
                  host.calls <-
                    host.calls
                    @ [ { name = path; status = "error"; input = Some input } ];
                  Error d))
    | "search" ->
        Ok (search host.entries (Option.value (field "input") ~default:Message.Null))
    | "api" -> (
        let url = match field "url" with Some (Message.String u) -> u | _ -> "" in
        match Codemode.api_path url with
        | Error message -> Error (diagnostic "ExecutionFailure" message)
        | Ok _ -> (
            match host.api with
            | Some api -> api url
            | None ->
                Error (diagnostic "ExecutionFailure" Codemode.api_unavailable_message)))
    | ("agent" | "llm" | "agent_start" | "worker") as kind -> (
        match host.handler.agents with
        | None ->
            Error
              (diagnostic "ExecutionFailure"
                 "agent() and llm() are not available in this session.")
        | Some agents ->
            let args =
              match field "args" with Some (Message.Array items) -> items | _ -> []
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
                  let op =
                    match field "op" with Some (Message.String o) -> o | _ -> ""
                  in
                  let id =
                    match field "id" with
                    | Some (Message.String id) -> id
                    | _ -> ""
                  in
                  agents.worker op (Message.String id :: args)))
    | other ->
        Error (diagnostic "ExecutionFailure" ("unknown reverse method " ^ other))
  in
  reverse_result host reverse_id outcome

let request host ~timeout_ms method_name params =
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
            | Some _ ->
                handle_reverse host msg;
                loop ()
            | None -> (
                match Json.find "id" msg with
                | Some (Json.Number raw) when int_of_string raw = id ->
                    Some
                      (match Json.find "result" msg with
                      | Some r -> message_of_json r
                      | None -> Message.Null)
                | _ -> loop ())))
  in
  loop ()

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
        ( Message.String (String.sub text 0 max),
          logs,
          true )

let execute host ~session_id ?(mode = Codemode.plain_mode) ?bindings:_ code =
  host.calls <- [];
  host.call_count <- 0;
  match Codemode.parse_input_blocks code with
  | Error e ->
      Failure
        {
          error =
            diagnostic ~line:e.line ~column:e.column e.kind e.message;
          logs = [];
          truncated = false;
          tool_calls = [];
        }
  | Ok parsed ->
      let inputs =
        match parsed.inputs with
        | None -> Message.Object []
        | Some pairs ->
            Message.Object
              (List.map (fun (k, v) -> (k, Message.String v)) pairs)
      in
      let timeout_ms =
        match host.limits.timeout_ms with Some t -> t + 5_000 | None -> 600_000
      in
      let response =
        request host ~timeout_ms "eval"
          (Message.Object
             [
               ("code", Message.String parsed.code);
               ("sessionID", Message.String session_id);
               ("inputs", inputs);
               ("repl", Message.Bool mode.repl);
               ("agents", Message.Bool mode.agents);
               ("full", Message.Bool mode.full);
             ])
      in
      (match response with
      | None ->
          Failure
            {
              error =
                diagnostic "TimeoutExceeded"
                  "Code Mode execution timed out.";
              logs = [];
              truncated = false;
              tool_calls = host.calls;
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
              let value, logs, truncated =
                truncate_output host.limits value logs
              in
              Success
                {
                  value;
                  warnings = [];
                  logs;
                  truncated;
                  tool_calls = host.calls;
                }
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
              Failure
                { error; logs; truncated = false; tool_calls = host.calls })
      | Some _ ->
          Failure
            {
              error = diagnostic "ExecutionFailure" "Code Mode host error.";
              logs = [];
              truncated = false;
              tool_calls = host.calls;
            })

(* ---------- repl snapshot / restore ---------- *)

type snapshot = { session_id : string; bindings : Message.json }

let snapshot host ~session_id =
  match
    request host ~timeout_ms:30_000 "snapshot"
      (Message.Object [ ("sessionID", Message.String session_id) ])
  with
  | Some (Message.Object fields) ->
      {
        session_id;
        bindings =
          Option.value (List.assoc_opt "bindings" fields)
            ~default:(Message.Object []);
      }
  | _ -> { session_id; bindings = Message.Object [] }

let snapshot_to_json snap =
  Message.Object
    [ ("sessionID", Message.String snap.session_id); ("bindings", snap.bindings) ]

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
      }
  | _ -> { session_id = ""; bindings = Message.Object [] }

let restore host ?(mode = Codemode.plain_mode) snap =
  ignore
    (request host ~timeout_ms:30_000 "restore"
       (Message.Object
          [
            ("sessionID", Message.String snap.session_id);
            ("bindings", snap.bindings);
            ("agents", Message.Bool mode.agents);
            ("full", Message.Bool mode.full);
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

let drop_session host ~session_id =
  ignore
    (request host ~timeout_ms:30_000 "drop"
       (Message.Object [ ("sessionID", Message.String session_id) ]))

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

let start_job host ~session_id ?(mode = Codemode.plain_mode) code =
  let id = "cm_" ^ Message.Identifier.ascending () in
  let job =
    {
      id;
      session_id;
      started_at = Unix.gettimeofday ();
      status = "running";
      outcome = None;
      claimed = false;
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
            let clone =
              spawn ~runtime:host.runtime ~entries:host.entries
                ~handler:host.handler ~limits:host.limits ?api:host.api ()
            in
            (match bindings with
            | Some snap -> restore clone ~mode snap
            | None -> ());
            let outcome = execute clone ~session_id ~mode code in
            shutdown clone;
            outcome
          with exn ->
            Failure
              {
                error =
                  diagnostic "ExecutionFailure" (Printexc.to_string exn);
                logs = [];
                truncated = false;
                tool_calls = [];
              }
        in
        Mutex.lock jobs_mutex;
        job.outcome <- Some outcome;
        job.status <-
          (match outcome with Success _ -> "completed" | Failure _ -> "error");
        let claimed = job.claimed in
        Mutex.unlock jobs_mutex;
        if not claimed then
          match !notice_handler with
          | None -> ()
          | Some handler ->
              let calls tool_calls =
                List.map
                  (fun c ->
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

(* ---------- execute tool registration (tool.ts) ---------- *)

let tool_name = "execute"
let tool_id = "opencode.tool.execute"

let definition ?(mode = Codemode.plain_mode) ?(wait = false) () : Tool_loop.definition =
  {
    name = tool_name;
    id = tool_id;
    description =
      Codemode.execute_description ~full:mode.full ~repl:mode.repl ~wait;
    permission_action = "execute";
    codemode = Tool_loop.Direct;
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
    ?(output_schemas = []) () =
  List.filter
    (fun (d : Tool_loop.definition) ->
      match d.codemode with
      | Tool_loop.Direct -> false
      | Tool_loop.Codemode -> true
      | Tool_loop.Full_codemode -> mode.full)
    Tool_loop.registry
  |> List.map
    (fun (d : Tool_loop.definition) ->
      entry ~path:d.name ~description:d.description
        ~freeform:(d.name = "patch")
        ?input_schema:(List.assoc_opt d.name input_schemas)
        ?output_schema:(List.assoc_opt d.name output_schemas)
        ())

(* Entries from arbitrary tool schemas (MCP/plugin tools):
   (path, description, input schema, output schema, freeform) *)
let entries_of_schemas tools =
  List.map
    (fun (path, description, input_schema, output_schema, freeform) ->
      entry ~path ~description ~freeform ~input_schema ?output_schema ())
    tools

let registry_handler ?agents (context : Tool_loop.context) =
  let context = { context with Tool_loop.codemode = true } in
  {
    call_tool =
      (fun path input ->
        let call =
          Tool_loop.call ~id:("codemode:" ^ path) ~name:path input
        in
        let settled = Tool_loop.execute_call context call in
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
           (fun c ->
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
           (fun c ->
             {
               Codemode.tool = c.name;
               status = c.status;
               input = c.input;
             })
           tool_calls)

(* Execute one execute-tool call; background/timeout inputs only in
   full mode, mirroring FullInput and job.ts: background starts at
   once, otherwise the call blocks up to timeout (default 2
   minutes) before the script moves to the background. *)
let execute_tool host ~session_id ?(mode = Codemode.plain_mode)
    ?(wait = false) input =
  let field name =
    match input with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  match field "code" with
  | Some (Message.String code) ->
      if not mode.full then
        Ok (format_outcome (execute host ~session_id ~mode code), None)
      else if field "background" = Some (Message.Bool true) then
        let job = start_job host ~session_id ~mode code in
        Ok (started_text ~wait job.id, Some job.id)
      else
        let timeout_ms =
          match field "timeout" with
          | Some (Message.Int n) -> Some n
          | Some (Message.Float f) -> Some (int_of_float f)
          | _ -> None
        in
        let job = start_job host ~session_id ~mode code in
        (match
           wait_job
             ~timeout_ms:(Option.value timeout_ms ~default:block_timeout_ms)
             job.id
         with
        | Some outcome ->
            ignore (claim_job job.id);
            Ok (format_outcome outcome, None)
        | None -> Ok (still_running_text ~wait ?timeout_ms job.id, Some job.id))
  | _ -> Error "execute requires a string code input."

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
      match execute_tool host ~session_id:context.session_id ~mode call.input with
      | Ok (text, job_id) ->
          Tool_loop.settle call
            (Tool_loop.Completed
               {
                 content = [ Message.ToolText { text } ];
                 metadata =
                   Option.map
                     (fun id -> [ ("jobID", Message.String id) ])
                     job_id;
                 output = Some (Message.String text);
               })
      | Error message -> Tool_loop.failed call "tool.execution" message)

let () = Tool_loop.execute_hook := Some dispatch
