(* Code Mode subsystem semantics, aligned 1:1 with the original:
   - codemode/catalog.ts (inventory -> rendered catalog blocks)
   - codemode/instructions.ts (render + update diff)
   - codemode/tool.ts (mode, execute description, qualified names,
     find, result formatting, progress row caps)
   - codemode/input-blocks.ts (@input heredoc blocks)
   - codemode/api.ts (opencode:///api/ path)
   - codemode/agents.ts (guide text, display rows)
   - tool/model-policy.ts (hidden tools per model / full codemode)
   The JS executor itself (packages/codemode runtime, repl, bun
   globals, snapshots) is not in this module; see gaps in commit. *)

(* ---- tool/model-policy.ts ---- *)

let full_codemode_hidden = [ "glob"; "grep"; "webfetch" ]

let uses_patch ~id ~model_id =
  let id = String.lowercase_ascii id in
  let model_id = String.lowercase_ascii model_id in
  let contains s sub =
    let ls = String.length s and lsub = String.length sub in
    let rec go i =
      i + lsub <= ls && (String.sub s i lsub = sub || go (i + 1))
    in
    lsub = 0 || go 0
  in
  (contains id "gpt-" || contains model_id "gpt-")
  && not (contains id "oss") && not (contains model_id "oss")
  && not (contains id "gpt-4") && not (contains model_id "gpt-4")

(* hidden tools; direct is always empty in the original *)
let model_tools_hidden ?model ~websearch ~full_codemode () =
  let hidden = ref [] in
  let add name = if not (List.mem name !hidden) then hidden := name :: !hidden in
  if not websearch then add "websearch";
  if full_codemode then List.iter add full_codemode_hidden;
  (match model with
  | Some (id, model_id) ->
      if uses_patch ~id ~model_id then (
        add "edit";
        add "write")
      else add "patch"
  | None -> ());
  List.rev !hidden

(* ---- codemode/tool.ts: mode + extensions ---- *)

type mode = { full : bool; agents : bool; repl : bool; subagent : bool }

let plain_mode = { full = false; agents = false; repl = false; subagent = false }

(* runExtensions: fetch always; full adds path+bun; agents adds agents *)
let run_extensions mode =
  [ "fetch" ]
  @ (if mode.full then [ "path"; "bun" ] else [])
  @ if mode.agents then [ "agents" ] else []

let execute_description_with_agents ~agents ~full ~repl ~wait =
  String.concat "\n"
    ([
       (if full then
          "Run OCaml in a confined Code Mode runtime to work with files and data, script tool calls and HTTP requests, and compose results."
        else
          "Run OCaml in a confined Code Mode runtime to script tool calls and HTTP requests and compose their results.");
       "Send plain OCaml exactly as written: no code fence, JSON or other wrapper. Tool calls are OCaml: let a = tools.read {|{\"path\":\"README.md\"}|} in return a.content";
       "The `session_id` value is the calling session's ID.";
       (if repl then
          "Persistent REPL: top-level variables persist across calls (redeclarable); keep reused data in variables instead of re-reading files or re-running commands."
        else "Each call is a fresh program; nothing carries over from earlier calls.");
       (if full then
          "`fetch` does HTTP: let r = fetch { url = \"https://..\"; method = \"POST\"; headers = {..}; body = \"..\" } in return r.body (r.status/r.ok/r.headers/r.url/r.redirected too; r.body collects the whole body, fetch_read r takes one {done; value} chunk at a time for streaming, fetch_text r / fetch_json r collect, fetch_cancel r drops it; a body is single-consume; fetch \"https://..\" for a plain GET). `Bun.file_text \"path\"`, `Bun.write { path = ..; data = .. }`, `Bun.glob { pattern = \"**/*.ml\"; cwd = .. }` (returns matched path strings), `Bun.file_exists`, `Bun.delete` access files. `Path.join [\"a\"; \"b\"]`, `Path.resolve [\"a\"]` (from the session directory), `Path.relative (\"a\", \"c\")`, `Path.dirname/basename/extname/parse`, `Path.sep`, `Path.posix.*`, `Path.win32.*` are pure path functions. No imports or timers. All other external access is via `tools`."
        else
          "`fetch` does HTTP: let r = fetch { url = \"https://..\"; method = \"POST\"; body = \"..\" } in return r.body (fetch_read r streams {done; value} chunks, fetch_text r / fetch_json r collect, fetch_cancel r drops it; fetch \"https://..\" for a plain GET). No imports, direct filesystem access or timers. All other external access is via `tools`.");
       "Inside `execute`, call only tools listed in the Code Mode catalog instructions or returned by `search`, via `tools` with their exact paths; ignore tools shown outside that catalog, which this runtime lacks. Don't infer or normalize names; keep bracket notation like `tools.<namespace>.[\"tool-name\"] input`. Input is a JSON literal {|..|}, a record { field = value }, or a value.";
       "Prefer an explicit `return`; if omitted, the final expression becomes the result. Bind steps with let .. in, access fields with x.field, index with x.(i), concatenate strings with ^.";
       "Every call completes before the next binding runs; dependent steps in order. Independent calls together with all [fun () -> tools.a ..; fun () -> tools.b ..]. Do as much as you can in one program.";
     ]
     @
     if agents then
       [
         "`agent { prompt = ..; agent = \"explore\"; schema = {..} }` starts a subagent and returns its result; `llm { prompt = .. }` makes one fast model call; `agent_start { agent = .. }` returns { id } for `worker_ask { id = w.id; prompt = .. }`, `worker_jobs { id = w.id }`, `worker_stop`, `worker_close`.";
       ]
     else []
    @
    if full then
      [
        (if wait then
           "If a script is still running after its timeout (2 minutes by default), it moves to the background and keeps going; `background: true` starts it there. Until it finishes, do other work, or call the top-level `wait` tool when you have nothing else to do to block and get its result. Don't poll, sleep, or run it again."
         else
           "If a script is still running after its timeout (2 minutes by default), it moves to the background and keeps going; `background: true` starts it there. You will be notified when it finishes. Don't poll, sleep, or run it again.");
        "Put multi-line text in an input block and read it as `inputs.<name>`; nothing in it needs escaping. Pick a tag absent from the text and close with a line of just that tag, not a comment; for a trailing newline, leave an empty line before it.";
        "// @input: readme <<'END'";
        "Run `npm run ${task}` from C:\\work\\app";
        "END";
        "let _ = tools.write { path = \"README.md\"; content = inputs.readme } in return \"done\"";
        "A multi-line command works the same way: `tools.shell { command = inputs.cmd }`.";
      ]
    else [])

let execute_description ~full ~repl ~wait =
  execute_description_with_agents ~agents:false ~full ~repl ~wait

let full_input_timeout_description =
  "Optional time in milliseconds to wait for the script before moving it to the background (default 120000). The script keeps running in the background after that; it is never stopped. With `background: true` the call returns immediately instead."

let full_input_background_description =
  "Start the script in the background and return its job ID at once, for work you don't need to wait on."

(* qualifiedName: namespace prefix when configured *)
let qualified_name ?namespace name =
  match namespace with None -> name | Some ns -> ns ^ "." ^ name

(* find: by registry id, else dotted path -> underscored id whose
   qualified name matches, else scan by qualified name *)
let find_tool tools name =
  match List.assoc_opt name tools with
  | Some registration -> Some (name, registration)
  | None ->
      let id = String.map (fun c -> if c = '.' then '_' else c) name in
      (match List.assoc_opt id tools with
      | Some registration when qualified_name registration = name ->
          Some (id, registration)
      | _ ->
          List.find_map
            (fun (entry_id, registration) ->
              if qualified_name registration = name then
                Some (entry_id, registration)
              else None)
            tools)

(* ---- codemode/catalog.ts ---- *)

type catalog_tool = {
  name : string;
  description : string;
  signature : string;
  pinned : bool;
  order : int;
}

type entry =
  | Tool of catalog_tool
  | Namespace of {
      name : string;
      description : string option;
      tools : entry list;
    }

type block =
  | Block_tool of string list * string
  | Block_namespace of string list * string
  | Block_unlisted of string list * string
  | Block_other of string
  | Block_more of string

type catalog = { header : string; blocks : block list }

let block_key = function
  | Block_other _ -> "other"
  | Block_more _ -> "more"
  | Block_tool (path, _) | Block_unlisted (path, _) ->
      "tool:" ^ String.concat "." path
  | Block_namespace (path, _) -> "namespace:" ^ String.concat "." path

let block_text = function
  | Block_tool (_, text)
  | Block_namespace (_, text)
  | Block_unlisted (_, text)
  | Block_other text
  | Block_more text ->
      text

(* tool-runtime.ts toolExpression *)
let identifier_segment s =
  let ok_first c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$'
  in
  let ok c = ok_first c || (c >= '0' && c <= '9') in
  String.length s > 0 && ok_first s.[0]
  && String.for_all ok s

let tool_expression path =
  "tools"
  ^ String.concat ""
      (List.map
         (fun segment ->
           if identifier_segment segment then "." ^ segment
           else "[\"" ^ String.escaped segment ^ "\"]")
         (String.split_on_char '.' path))

(* The executor is the confined OCaml subset (Codemode_ocaml);
   the original's JavaScript wording would send the model to the
   JS migration error, so the catalog header states the real
   language and call forms. Signatures still describe input/output
   fields in type notation; they are not call syntax. *)
let search_signature =
  "search \"query\"  or  search { query = \"...\"; namespace = \"...\"; limit = 10; offset = 0 }  (every field optional), returning { items; remaining; next } where each item is { path; description; signature }"

let header =
  "# Code Mode\n\n\
   The tools and namespaces below, and `search`, cannot be called directly: they only work as OCaml inside `execute` (a confined OCaml subset; JavaScript/TypeScript programs are rejected). Every other tool you have is a normal tool call: call it directly, never inside `execute`.\n\n\
   Tools with signatures below are ready to call on `tools` as OCaml: `let r = tools.ns.tool_name { field = value } in return r` (no `await`, no call parentheses; input is a record `{ field = value }`, a JSON literal `{|...|}`, or a plain value). For any other tool (standalone tools without signatures, or tools in a namespace) call `search \"query\"` first and use the exact `path` it returns, for example `tools.github.get_issue { id = 1 }`. Search before saying you can't do something. Never guess names or arguments.\n\n\
   - " ^ search_signature

let trim s =
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let n = String.length s in
  let i = ref 0 and j = ref (n - 1) in
  while !i < n && is_space s.[!i] do
    incr i
  done;
  while !j >= !i && is_space s.[!j] do
    decr j
  done;
  if !j < !i then "" else String.sub s !i (!j - !i + 1)

let trim_end s =
  let n = String.length s in
  let j = ref (n - 1) in
  while !j >= 0 && (s.[!j] = ' ' || s.[!j] = '\t' || s.[!j] = '\r') do
    decr j
  done;
  String.sub s 0 (!j + 1)

let listing tag path head description suffix =
  let lines =
    String.split_on_char '\n' (trim (Option.value description ~default:""))
  in
  let first, rest =
    match lines with [] -> ("", []) | first :: rest -> (first, rest)
  in
  let text =
    String.concat "\n"
      ((("- " ^ head
        ^ (if first = "" then "" else " // " ^ trim_end first)
        ^ suffix)
       :: List.map (fun line -> trim_end ("  // " ^ line)) rest))
  in
  let text =
    if List.length path = 1 then text
    else
      String.concat "\n"
        (List.map (fun line -> "  " ^ line) (String.split_on_char '\n' text))
  in
  match tag with
  | `Tool -> Block_tool (path, text)
  | `Namespace -> Block_namespace (path, text)

let sentence_of description =
  let first =
    match String.split_on_char '\n' (trim description) with
    | [] -> ""
    | first :: _ -> trim first
  in
  let n = String.length first in
  let rec go i =
    if i >= n then first
    else if
      (first.[i] = '.' || first.[i] = '!' || first.[i] = '?')
      && (i + 1 = n || first.[i + 1] = ' ' || first.[i + 1] = '\t')
    then String.sub first 0 (i + 1)
    else go (i + 1)
  in
  go 0

(* util/token.ts estimate: round(length / CHARS_PER_TOKEN) *)
let token_estimate s =
  max 0 (int_of_float (Float.round (float_of_int (String.length s) /. 4.)))

let other_budget = 2_000

let other_blocks unpinned =
  if unpinned = [] then []
  else
    let shown = ref [] and total = ref 0 and stopped = ref false in
    List.iter
      (fun (tool : catalog_tool) ->
        if not !stopped then (
          let sentence = sentence_of tool.description in
          let text =
            "- " ^ tool_expression tool.name
            ^ if sentence = "" then "" else " // " ^ sentence
          in
          total := !total + token_estimate text;
          if !total > other_budget then stopped := true
          else shown := (tool.name, text) :: !shown))
      unpinned;
    let shown =
      List.sort (fun (a, _) (b, _) -> String.compare a b) (List.rev !shown)
    in
    [ Block_other "Other tools (look up the signature with `search \"query\"` before calling):" ]
    @ List.map (fun (name, text) -> Block_unlisted ([ name ], text)) shown
    @
    if List.length shown = List.length unpinned then []
    else [ Block_more "More tools aren't listed here: find them with `search \"query\"`." ]

let by_name a b = String.compare a b

let entry_name = function
  | Tool tool -> tool.name
  | Namespace { name; _ } -> name

let rec has_tools = function
  | Tool _ -> true
  | Namespace { tools; _ } -> List.exists has_tools tools

let described description =
  match description with None -> false | Some d -> trim d <> ""

let rec folded tools =
  List.concat_map
    (function
      | Tool tool -> [ tool ]
      | Namespace { description; tools; _ } ->
          if described description then [] else folded tools)
    tools

let more_suffix tools =
  if
    List.exists (fun (t : catalog_tool) -> t.pinned) tools
    && List.exists (fun (t : catalog_tool) -> not t.pinned) tools
  then " (more: search)"
  else ""

let rec namespace_blocks parent = function
  | Tool _ -> []
  | Namespace { name; description; tools } as ns ->
      if not (has_tools ns) then []
      else
        let path = parent @ [ name ] in
        let own =
          if parent = [] || described description then
            [
              listing `Namespace path (String.concat "." path) description
                (more_suffix (folded tools));
            ]
          else []
        in
        own
        @ List.concat_map
            (function
              | Namespace _ as child -> namespace_blocks path child
              | Tool tool ->
                  if tool.pinned then
                    [
                      listing `Tool (path @ [ tool.name ]) tool.signature
                        (Some tool.description) "";
                    ]
                  else [])
            (List.sort
               (fun a b -> by_name (entry_name a) (entry_name b))
               tools)

let build_catalog inventory =
  let entries =
    List.sort (fun a b -> by_name (entry_name a) (entry_name b)) inventory
  in
  let tools =
    List.filter_map (function Tool tool -> Some tool | Namespace _ -> None) entries
  in
  {
    header;
    blocks =
      List.concat_map
        (fun (tool : catalog_tool) ->
          if tool.pinned then
            [ listing `Tool [ tool.name ] tool.signature (Some tool.description) "" ]
          else [])
        tools
      @ other_blocks
          (List.sort
             (fun (a : catalog_tool) (b : catalog_tool) -> compare a.order b.order)
             (List.filter (fun (t : catalog_tool) -> not t.pinned) tools))
      @ List.concat_map
          (function Namespace _ as ns -> namespace_blocks [] ns | Tool _ -> [])
          entries;
  }

(* ---- codemode/instructions.ts ---- *)

let empty_catalog_text =
  "No Code Mode tools are currently available. Later Code Mode catalog updates may add or remove tools. Do not call `execute` unless there is at least one available Code Mode tool."

let removed_text =
  "The `execute` tool is no longer available. Permitted tools are now available as direct tool calls."

let standalone = function
  | Block_other _ | Block_unlisted _ | Block_more _ -> true
  | Block_tool (path, _) -> List.length path = 1
  | Block_namespace _ -> false

let section title body =
  if body = "" then [] else [ title ^ "\n" ^ body ]

let render_catalog catalog =
  if catalog.blocks = [] then empty_catalog_text
  else
    let text blocks = String.concat "\n" (List.map block_text blocks) in
    String.concat "\n\n"
      ([ catalog.header ]
      @ section "## Tools\n" (text (List.filter standalone catalog.blocks))
      @ section
          "## Namespaces\n\nA namespace is not a tool. Call `search { namespace = \"...\" }` to find its tools."
          (text (List.filter (fun b -> not (standalone b)) catalog.blocks)))

let dedent2 text =
  String.concat "\n"
    (List.map
       (fun line ->
         if String.length line >= 2 && String.sub line 0 2 = "  " then
           String.sub line 2 (String.length line - 2)
         else line)
       (String.split_on_char '\n' text))

let update_catalog previous current =
  if previous.blocks = [] && current.blocks = [] then None
  else
    let replacement =
      "Code Mode catalog updated. This catalog replaces the previous one:\n\n"
      ^ render_catalog current
    in
    if
      previous.blocks = [] || current.blocks = []
      || previous.header <> current.header
    then Some replacement
    else
      let before =
        List.map (fun b -> (block_key b, block_text b)) previous.blocks
      in
      let after = List.map block_key current.blocks in
      let upserted =
        List.filter
          (fun b -> List.assoc_opt (block_key b) before <> Some (block_text b))
          current.blocks
      in
      let removed =
        List.filter (fun b -> not (List.mem (block_key b) after)) previous.blocks
      in
      let listed_top =
        List.concat_map
          (function
            | Block_namespace ([ name ], _) -> [ name ] | _ -> [])
          current.blocks
      in
      let dropped =
        List.concat_map
          (function Block_namespace (path, _) -> [ path ] | _ -> [])
          removed
      in
      let gone =
        List.filter_map
          (fun path ->
            match path with
            | top :: _ when not (List.mem top listed_top) ->
                Some (String.concat "." path)
            | _ -> None)
          dropped
      in
      let unlisted_entries =
        List.filter_map
          (fun path ->
            match path with
            | top :: _ when List.mem top listed_top ->
                Some (String.concat "." path)
            | _ -> None)
          dropped
      in
      let starts_with s prefix =
        String.length s >= String.length prefix
        && String.sub s 0 (String.length prefix) = prefix
      in
      let outer =
        List.filter
          (fun name ->
            not
              (List.exists
                 (fun parent -> parent <> name && starts_with name (parent ^ "."))
                 gone))
          gone
      in
      let kept =
        List.filter
          (function
            | Block_other _ | Block_more _ -> true
            | Block_tool (path, _)
            | Block_namespace (path, _)
            | Block_unlisted (path, _) ->
                not
                  (List.exists
                     (fun name ->
                       starts_with (String.concat "." path) (name ^ "."))
                     gone))
          removed
      in
      let listed tag =
        List.concat_map
          (function
            | Block_tool (path, text) when tag = `Tool ->
                [ if List.length path = 1 then text else dedent2 text ]
            | Block_namespace (path, text) when tag = `Namespace ->
                [ if List.length path = 1 then text else dedent2 text ]
            | _ -> [])
          upserted
      in
      let names tag =
        String.concat ", "
          (List.concat_map
             (function
               | Block_tool (path, _) when tag = `Tool ->
                   [ tool_expression (String.concat "." path) ]
               | Block_unlisted (path, _) when tag = `Unlisted ->
                   [ tool_expression (String.concat "." path) ]
               | _ -> [])
             kept)
      in
      let heading =
        List.find_opt (function Block_other _ -> true | _ -> false) current.blocks
      in
      let others =
        List.filter
          (function
            | Block_unlisted _ | Block_other _ | Block_more _ -> true
            | _ -> false)
          upserted
      in
      let unlisted_names = if heading = None then "" else names `Unlisted in
      let inline title body =
        if body = "" then [] else [ title ^ " " ^ body ^ "." ]
      in
      let parts =
        [ "Code Mode catalog updated." ]
        @ section "Added or updated tools (replaces any earlier signature):"
            (String.concat "\n" (listed `Tool))
        @ section "Added or updated namespaces (replaces any earlier entry):"
            (String.concat "\n" (listed `Namespace))
        @ (match heading with
          | None -> []
          | Some heading_block ->
              if others = [] then []
              else
                [
                  String.concat "\n"
                    ([ block_text heading_block ]
                    @ List.concat_map
                        (function Block_unlisted (_, t) -> [ t ] | _ -> [])
                        others
                    @ List.concat_map
                        (function Block_more t -> [ t ] | _ -> [])
                        others);
                ])
        @ (if
             heading <> None
             && List.exists (function Block_more _ -> true | _ -> false) kept
           then [ "Every other tool is listed now." ]
           else [])
        @ (if
             heading = None
             && List.exists (function Block_other _ -> true | _ -> false) kept
           then [ "No other tools are listed now." ]
           else [])
        @ inline "No longer listed (search before calling; the tool may be gone):"
            unlisted_names
        @ inline "Signatures removed (search before calling; the tool may be gone):"
            (names `Tool)
        @ inline "Namespaces no longer available (do not call):"
            (String.concat ", " (List.map (fun n -> "`" ^ n ^ "`") outer))
        @ inline "Namespace entries removed (search before calling):"
            (String.concat ", "
               (List.map (fun n -> "`" ^ n ^ "`") unlisted_entries))
      in
      if List.length parts = 1 then None
      else
        let text = String.concat "\n\n" parts in
        Some (if String.length text < String.length replacement then text else replacement)

(* instructions.ts make: the catalog is an independent instructions
   entry under core/codemode, not part of the execute description.
   The stored value is the rendered catalog (header + tagged
   blocks, catalog.ts Rendered codec), so a later catalog diffs
   against exactly the text the model was shown. No inventory is a
   removal, rendered with removed_text. *)
let instructions_key = "core/codemode"

let block_to_json = function
  | Block_tool (path, text) ->
      Json.Object
        [
          ("_tag", Json.String "tool");
          ("path", Json.Array (List.map (fun p -> Json.String p) path));
          ("text", Json.String text);
        ]
  | Block_namespace (path, text) ->
      Json.Object
        [
          ("_tag", Json.String "namespace");
          ("path", Json.Array (List.map (fun p -> Json.String p) path));
          ("text", Json.String text);
        ]
  | Block_unlisted (path, text) ->
      Json.Object
        [
          ("_tag", Json.String "unlisted");
          ("path", Json.Array (List.map (fun p -> Json.String p) path));
          ("text", Json.String text);
        ]
  | Block_other text ->
      Json.Object [ ("_tag", Json.String "other"); ("text", Json.String text) ]
  | Block_more text ->
      Json.Object [ ("_tag", Json.String "more"); ("text", Json.String text) ]

let catalog_to_json catalog =
  Json.Object
    [
      ("header", Json.String catalog.header);
      ("blocks", Json.Array (List.map block_to_json catalog.blocks));
    ]

let block_of_json value =
  let text = Option.bind (Json.find "text" value) Json.as_string in
  let path =
    match Json.find "path" value with
    | Some (Json.Array items) ->
        let parts = List.map Json.as_string items in
        if List.for_all Option.is_some parts then
          Some (List.filter_map Fun.id parts)
        else None
    | _ -> None
  in
  match (Option.bind (Json.find "_tag" value) Json.as_string, text, path) with
  | Some "tool", Some text, Some path -> Some (Block_tool (path, text))
  | Some "namespace", Some text, Some path ->
      Some (Block_namespace (path, text))
  | Some "unlisted", Some text, Some path -> Some (Block_unlisted (path, text))
  | Some "other", Some text, _ -> Some (Block_other text)
  | Some "more", Some text, _ -> Some (Block_more text)
  | _ -> None

let catalog_of_json value =
  match
    ( Option.bind (Json.find "header" value) Json.as_string,
      Json.find "blocks" value )
  with
  | Some header, Some (Json.Array items) ->
      let blocks = List.map block_of_json items in
      if List.for_all Option.is_some blocks then
        Some { header; blocks = List.filter_map Fun.id blocks }
      else None
  | _ -> None

let instructions_source inventory =
  Instructions.make_source ~key:instructions_key ~encode:catalog_to_json
    ~decode:catalog_of_json
    ~read:(fun () ->
      match inventory with
      | None -> Instructions.Input_removed
      | Some entries -> Instructions.Input_value (build_catalog entries))
    ~initial:render_catalog ~changed:update_catalog
    ~removed:(fun _ -> Some removed_text) ()

(* ---- codemode/input-blocks.ts ---- *)

type diagnostic = { kind : string; message : string; line : int; column : int }

type parsed_inputs = {
  code : string;
  inputs : (string * string) list option;
  collision : (int * int) option;
}

let strip_cr line =
  if String.length line > 0 && line.[String.length line - 1] = '\r' then
    String.sub line 0 (String.length line - 1)
  else line

let parse_input_blocks source =
  let lines = Array.of_list (String.split_on_char '\n' source) in
  let n = Array.length lines in
  let ident s =
    String.length s > 0
    && (let c = s.[0] in
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$')
    && String.for_all
         (fun c ->
           (c >= 'a' && c <= 'z')
           || (c >= 'A' && c <= 'Z')
           || (c >= '0' && c <= '9')
           || c = '_' || c = '$')
         s
  in
  (* OPENER pattern from input-blocks.ts *)
  let opener line =
    let line = strip_cr line in
    let len = String.length line in
    let i = ref 0 in
    let skip_space () =
      while !i < len && (line.[!i] = ' ' || line.[!i] = '\t') do
        incr i
      done
    in
    let expect s =
      let l = String.length s in
      if !i + l <= len && String.sub line !i l = s then (
        i := !i + l;
        true)
      else false
    in
    let take_ident () =
      let start = !i in
      while
        !i < len
        &&
        let c = line.[!i] in
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_' || c = '$'
      do
        incr i
      done;
      String.sub line start (!i - start)
    in
    skip_space ();
    if not (expect "//") then None
    else (
      skip_space ();
      if not (expect "@input:") then None
      else (
        skip_space ();
        let name = take_ident () in
        skip_space ();
        if not (ident name && expect "<<") then None
        else (
          skip_space ();
          let quote =
            if !i < len && (line.[!i] = '\'' || line.[!i] = '"') then (
              let q = line.[!i] in
              incr i;
              Some q)
            else None
          in
          let tag = take_ident () in
          let quote_ok =
            match quote with
            | None -> true
            | Some q -> !i < len && line.[!i] = q && (incr i; true)
          in
          skip_space ();
          if ident tag && quote_ok && !i = len then Some (name, tag) else None)))
  in
  let inputs = ref [] in
  let openers = ref [] in
  let program = Array.make n "" in
  let started = ref false in
  let error = ref None in
  let index = ref 0 in
  while !index < n && !error = None do
    let i = !index in
    match opener lines.(i) with
    | Some (name, tag) ->
        let close = ref (-1) in
        for j = i + 1 to n - 1 do
          if !close = -1 && strip_cr lines.(j) = tag then close := j
        done;
        if !close = -1 && !started then (
          if trim lines.(i) <> "" then started := true;
          program.(i) <- lines.(i);
          incr index)
        else if List.mem_assoc name !inputs then
          error :=
            Some
              {
                kind = "ParseError";
                message =
                  Printf.sprintf
                    "SyntaxError: duplicate input block name \"%s\" at <program>:%d:1"
                    name (i + 1);
                line = i + 1;
                column = 1;
              }
        else if !close = -1 then
          error :=
            Some
              {
                kind = "ParseError";
                message =
                  Printf.sprintf
                    "SyntaxError: input block \"%s\" has no closing %s line at <program>:%d:1"
                    name tag (i + 1);
                line = i + 1;
                column = 1;
              }
        else (
          let body =
            strip_cr
              (String.concat "\n"
                 (Array.to_list (Array.sub lines (i + 1) (!close - i - 1))))
          in
          inputs := !inputs @ [ (name, body) ];
          openers := !openers @ [ (tag, i) ];
          index := !close + 1)
    | None ->
        if trim lines.(i) <> "" then started := true;
        program.(i) <- lines.(i);
        incr index
  done;
  match !error with
  | Some error -> Error error
  | None ->
      let collision = ref None in
      Array.iteri
        (fun i line ->
          if !collision = None then
            match
              List.find_opt
                (fun (tag, opener_index) ->
                  tag = strip_cr line && opener_index < i)
                (List.rev !openers)
            with
            | Some (_, opener_index) -> collision := Some (i + 1, opener_index + 1)
            | None -> ())
        program;
      Ok
        {
          code = String.concat "\n" (Array.to_list program);
          inputs = (if !inputs = [] then None else Some !inputs);
          collision = !collision;
        }

let explain_input_error parsed error =
  match parsed.collision with
  | None -> error
  | Some (line, opener) ->
      if error.kind <> "ParseError" then error
      else
        let marker = "\n    at " in
        let rec find i =
          if i + String.length marker > String.length error.message then None
          else if String.sub error.message i (String.length marker) = marker
          then Some i
          else find (i + 1)
        in
        let at = find 0 in
        let text =
          match at with
          | None -> error.message
          | Some i -> String.sub error.message 0 i
        in
        {
          error with
          message =
            text
            ^ (if String.length text > 0 && text.[String.length text - 1] = '.'
               then ""
               else ".")
            ^ Printf.sprintf
                " Line %d equals the tag of the input block opened at line %d; if the block ended early before line %d, pick a tag the text doesn't contain."
                line opener line
            ^ (match at with
              | None -> ""
              | Some i ->
                  String.sub error.message i (String.length error.message - i));
        }

(* ---- codemode/api.ts ---- *)

let api_unavailable_message = "opencode:// URLs are unavailable in this environment."

let api_disabled_message =
  "opencode:// URLs are off. In a local or dev build, enable them with OPENCODE_FLAGS=opencode_api or \"experimental\": { \"opencode_api\": true }."

let api_path raw =
  let prefix = "opencode:///" in
  let starts s p =
    String.length s >= String.length p && String.sub s 0 (String.length p) = p
  in
  if starts raw prefix then
    let rest = String.sub raw (String.length prefix - 1) (String.length raw - String.length prefix + 1) in
    (* rest is /api/... plus optional ?query; fragment is dropped by URL *)
    let rest =
      match String.index_opt rest '#' with
      | Some i -> String.sub rest 0 i
      | None -> rest
    in
    if starts rest "/api/" then Ok rest
    else
      Error
        (Printf.sprintf
           "Invalid opencode URI \"%s\": use opencode:///api/..., for example \"opencode:///api/session\"."
           raw)
  else
    Error
      (Printf.sprintf
         "Invalid opencode URI \"%s\": use opencode:///api/..., for example \"opencode:///api/session\"."
         raw)

(* ---- codemode/agents.ts ---- *)

let agents_metadata_key = "codemodeAgent"
let agents_output_tool = "structured_output"

let agents_removed_text =
  "agent(), agent.start() and llm() are no longer available in Code Mode scripts."

(* display rows for progress *)
let agents_display name args =
  let field key = function
    | Message.Object fields -> (
        match List.assoc_opt key fields with
        | Some (Message.String value) -> Some value
        | _ -> None)
    | _ -> None
  in
  let has_field key = function
    | Message.Object fields -> List.mem_assoc key fields
    | _ -> false
  in
  if name = "agent.start" then
    let options = match args with first :: _ -> first | [] -> Message.Null in
    List.filter_map
      (fun key ->
        Option.map (fun v -> (key, Message.String v)) (field key options))
      [ "label"; "agent"; "model" ]
  else
    let prompt =
      match args with Message.String s :: _ -> s | _ -> ""
    in
    let options = match args with _ :: second :: _ -> second | _ -> Message.Null in
    let prompt =
      if Tui_util.utf8_length prompt > 200 then Tui_util.utf8_prefix prompt 199 ^ "…"
      else prompt
    in
    [ ("prompt", Message.String prompt) ]
    @ List.filter_map
        (fun key ->
          Option.map (fun v -> (key, Message.String v)) (field key options))
        ([ "label" ] @ (if name = "agent" then [ "agent" ] else []) @ [ "model" ])
    @ if has_field "schema" options then [ ("schema", Message.Bool true) ] else []

(* ---- codemode/tool.ts: result formatting ---- *)

type execute_call = {
  tool : string;
  status : string; (* running | completed | error | interrupted *)
  input : Message.json option;
}

let json_compact value =
  let rec go = function
    | Message.Null -> "null"
    | Message.Bool b -> if b then "true" else "false"
    | Message.Int i -> string_of_int i
    | Message.Float f -> Printf.sprintf "%g" f
    | Message.String s -> "\"" ^ String.escaped s ^ "\""
    | Message.Array items -> "[" ^ String.concat "," (List.map go items) ^ "]"
    | Message.Object fields ->
        "{"
        ^ String.concat ","
            (List.map (fun (k, v) -> "\"" ^ String.escaped k ^ "\":" ^ go v) fields)
        ^ "}"
  in
  go value

let call_line call limit =
  let input = json_compact (Option.value call.input ~default:(Message.Object [])) in
  let input =
    if Tui_util.utf8_length input > limit then Tui_util.utf8_prefix input limit ^ "…"
    else input
  in
  call.tool ^ "(" ^ input ^ ")"

let format_result ~ok ~value ~error_message ~error_kind ~suggestions ~warnings
    ~logs calls =
  let output =
    if ok then
      match value with
      | Some (Message.String s) -> s
      | Some v -> json_compact v
      | None -> "null"
    else
      let failed = List.filter (fun c -> c.status = "error") calls in
      let failed_part =
        if List.length failed = 1 && List.length calls >= 2 then
          [ ""; "Failed call: " ^ call_line (List.hd failed) 300 ]
        else []
      in
      let ran =
        List.filter
          (fun c -> c.status = "completed" || c.status = "interrupted")
          calls
      in
      let ran_part =
        if ran = [] then []
        else
          let shown =
            let n = List.length ran in
            if n > 10 then
              let rec drop k = function
                | [] -> []
                | _ :: rest when k > 0 -> drop (k - 1) rest
                | list -> list
              in
              drop (n - 10) ran
            else ran
          in
          [ ""; "Tool calls that already ran; a failed script doesn't undo them:" ]
          @ (if List.length ran > 10 then
               [ Printf.sprintf "- … %d earlier calls" (List.length ran - 10) ]
             else [])
          @ List.map
              (fun call ->
                "- " ^ call_line call 150
                ^ if call.status = "interrupted" then
                    " (interrupted; it may have partly run)"
                  else "")
              shown
      in
      trim
        (String.concat "\n"
           ([ error_message ]
           @ List.filter
               (fun hint ->
                 let rec contains i =
                   i + String.length hint <= String.length error_message
                   && (String.sub error_message i (String.length hint) = hint
                      || contains (i + 1))
                 in
                 not (contains 0))
               suggestions
           @ (if error_kind = "ToolFailure" then failed_part else [])
           @ ran_part))
  in
  let warnings_part =
    if ok && warnings <> [] then
      Some
        ("Warnings:\n"
        ^ String.concat "\n"
            (List.map (fun (kind, message) -> "- [" ^ kind ^ "] " ^ message) warnings))
    else None
  in
  let logs_part =
    if logs <> [] then Some ("Logs:\n" ^ String.concat "\n" logs) else None
  in
  let value_part =
    if ok && value = Some Message.Null && (warnings_part <> None || logs_part <> None)
    then None
    else Some output
  in
  String.concat "\n\n"
    (List.filter_map
       (fun part ->
         match part with Some text when text <> "" -> Some text | _ -> None)
       [ value_part; warnings_part; logs_part ])

(* progress row input caps *)
let row_string_chars = 16_000
let row_budget_chars = 1_000_000
let row_preview_chars = 200

let cap_input shown input =
  let rec cap = function
    | Message.String s ->
        let limit =
          if !shown < row_budget_chars then row_string_chars
          else row_preview_chars
        in
        shown := !shown + min (Tui_util.utf8_length s) limit;
        if Tui_util.utf8_length s > limit then
          Message.String
            (Tui_util.utf8_prefix s limit
            ^ Printf.sprintf "… [%d more chars]"
                (Tui_util.utf8_length s - limit))
        else Message.String s
    | Message.Array items -> Message.Array (List.map cap items)
    | Message.Object fields ->
        Message.Object (List.map (fun (k, v) -> (k, cap v)) fields)
    | other -> other
  in
  match input with
  | Message.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, cap v)) fields)
  | other -> other

let display_input = function
  | None -> None
  | Some Message.Null -> None
  | Some (Message.Object [] ) -> None
  | Some (Message.Object _ as value) -> Some value
  | Some value -> Some (Message.Object [ ("input", value) ])
