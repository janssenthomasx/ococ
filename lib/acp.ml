(* ACP (Agent Client Protocol) server aligned with opencode
   packages/cli/src/acp/{agent,service,error,capabilities,directories,
   prompt,translate,connection}.ts and commands/handlers/acp.ts.

   The original serves newline-delimited JSON-RPC over stdio
   (ndJsonStream on stdout/stdin), delegating session work to the
   standalone server client. This module implements the wire layer:
   request dispatch, initialize/authenticate, session lifecycle,
   prompt/cancel, session/update notifications and the error mapping
   of error.ts. The prompt turn itself is injected by the caller
   (transport seam), mirroring how the original injects the server
   client; cli.ml wires it to the runner transport. *)

let protocol_version = 1
let auth_method_id = "opencode-login"
let child_session_updates_meta = "opencode/child-session-updates"
let default_version = "2.5.1"

(* --- JSON helpers --- *)

let obj fields = Json.Object fields
let str s = Json.String s
let bool b = Json.Bool b
let int i = Json.Number (string_of_int i)
let arr items = Json.Array items

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let field name json = Json.find name json
let string_field name json = Option.bind (field name json) Json.as_string
let array_field name json = Option.bind (field name json) Json.as_array

(* --- errors (acp/error.ts toRequestError) --- *)

type rpc_error = { code : int; message : string; data : Json.t }

let invalid_params ?(data = obj []) message =
  { code = -32602; message = "Invalid params: " ^ message; data }

let internal_error ?(data = obj []) message =
  { code = -32603; message = "Internal error: " ^ message; data }

let session_not_found session_id =
  invalid_params
    ~data:(obj [ ("sessionId", str session_id) ])
    ("session not found: " ^ session_id)

let session_directory_mismatch ~session_id ~cwd ~directory =
  invalid_params
    ~data:
      (obj
         [
           ("sessionId", str session_id);
           ("cwd", str cwd);
           ("directory", str directory);
         ])
    (Printf.sprintf "session %s does not belong to cwd: %s" session_id cwd)

let unknown_config_option config_id =
  invalid_params
    ~data:(obj [ ("configId", str config_id) ])
    ("unknown config option: " ^ config_id)

let model_not_found ?provider_id model_id =
  invalid_params
    ~data:
      (obj
         (opt_field "providerId" (Option.map str provider_id)
            [ ("modelId", str model_id) ]))
    ("model not found: " ^ model_id)

let effort_not_found effort =
  invalid_params ~data:(obj [ ("effort", str effort) ])
    ("effort not found: " ^ effort)

let mode_not_found mode =
  invalid_params ~data:(obj [ ("mode", str mode) ])
    ("mode not found: " ^ mode)

let invalid_additional_directory directory =
  invalid_params
    ~data:(obj [ ("additionalDirectory", str directory) ])
    ("additional directory must be an absolute path without glob \
      characters: "
    ^ directory)

let auth_required =
  {
    code = -32000;
    message = "Authentication required: provider authentication required";
    data = obj [];
  }

let unknown_auth_method method_id =
  invalid_params
    ~data:(obj [ ("methodId", str method_id) ])
    ("unknown auth method: " ^ method_id)

let invalid_request ?field message =
  invalid_params
    ~data:(obj (opt_field "field" (Option.map str field) []))
    message

let service_failure ?service ?error_name ?status ?retry_after_ms message =
  let data =
    []
    |> opt_field "service" (Option.map str service)
    |> opt_field "errorName" (Option.map str error_name)
    |> opt_field "status" (Option.map int status)
    |> opt_field "retryAfterMs" (Option.map int retry_after_ms)
  in
  internal_error ~data:(obj data) message

let server_unavailable =
  internal_error
    ~data:(obj [ ("errorName", str "ServerUnavailable") ])
    "OpenCode server is unavailable"

(* error.ts CatalogNotReadyError + agent.ts mapping: a catalog that
   still has no models (or no primary agents) after the load poll
   surfaces as a service failure, not invalid params. *)
type catalog_not_ready_reason = Models | Agents

let catalog_not_ready reason =
  service_failure ~error_name:"CatalogNotReady"
    (match reason with
     | Models -> "No models are available"
     | Agents -> "No primary agents are available")

let is_catalog_not_ready error =
  error.code = -32603
  && field "errorName" error.data = Some (Json.String "CatalogNotReady")

(* error.ts fromUnknown: never leak raw defect details. *)
let from_unknown () = service_failure "Internal service failure"

let error_json error =
  (* ndJsonStream parse errors carry no data field in the
     original; Json.Null is the omit sentinel. *)
  obj
    ([ ("code", int error.code); ("message", str error.message) ]
    @ if error.data = Json.Null then [] else [ ("data", error.data) ])

(* --- client capabilities (acp/capabilities.ts) --- *)

type capabilities = {
  child_session_updates : bool;
  form_elicitation : bool;
  compaction : bool;
}

let no_capabilities =
  { child_session_updates = false; form_elicitation = false; compaction = false }

let present = function None | Some Json.Null -> false | Some _ -> true

let parse_capabilities client =
  match client with
  | None -> no_capabilities
  | Some client ->
      let meta = field "_meta" client in
      let child =
        match Option.bind meta (field child_session_updates_meta) with
        | Some (Json.Bool true) -> true
        | _ -> false
      in
      let elicitation = field "elicitation" client in
      let session = field "session" client in
      {
        child_session_updates = child;
        form_elicitation =
          present (Option.bind elicitation (field "form"));
        compaction = present (Option.bind session (field "compaction"));
      }

(* --- initialize / authenticate (acp/service.ts) --- *)

let initialize_result ?(version = default_version) params =
  let client = field "clientCapabilities" params in
  let auth_terminal =
    match Option.bind client (field "auth") with
    | Some auth -> (
        (* JS truthiness: auth.terminal false/null/0/"" adds nothing *)
        match field "terminal" auth with
        | Some (Json.Bool true) | Some (Json.Object _) | Some (Json.Array _)
          ->
            true
        | Some (Json.String value) -> value <> ""
        | Some (Json.Number value) -> value <> "0" && value <> "0.0"
        | _ -> false)
    | None -> false
  in
  let terminal_auth_meta =
    match Option.bind client (field "_meta") with
    | Some meta -> (
        match field "terminal-auth" meta with
        | Some (Json.Bool true) -> true
        | _ -> false)
    | None -> false
  in
  let auth_method =
    let base =
      [
        ("description", str "Run `opencode auth login` in the terminal");
        ("name", str "Login with opencode");
        ("id", str auth_method_id);
      ]
    in
    let base =
      if auth_terminal then
        base @ [ ("type", str "terminal"); ("args", arr [ str "--login" ]) ]
      else base
    in
    let base =
      if terminal_auth_meta then
        base
        @ [
            ( "_meta",
              obj
                [
                  ( "terminal-auth",
                    obj
                      [
                        ("command", str "opencode");
                        ("args", arr [ str "auth"; str "login" ]);
                        ("label", str "OpenCode Login");
                      ] );
                ] );
          ]
      else base
    in
    obj base
  in
  obj
    [
      ("protocolVersion", int protocol_version);
      ( "agentCapabilities",
        obj
          [
            ("loadSession", bool true);
            ( "mcpCapabilities",
              obj [ ("http", bool true); ("sse", bool false) ] );
            ( "promptCapabilities",
              obj [ ("embeddedContext", bool true); ("image", bool true) ]
            );
            ( "sessionCapabilities",
              obj
                [
                  ("additionalDirectories", obj []);
                  ("close", obj []);
                  ("delete", obj []);
                  ("fork", obj []);
                  ("list", obj []);
                  ("resume", obj []);
                ] );
            ( "_meta",
              obj [ (child_session_updates_meta, bool true) ] );
          ] );
      ("authMethods", arr [ auth_method ]);
      ("_meta", obj [ ("steering", obj [ ("supported", bool true) ]) ]);
      ( "agentInfo",
        obj [ ("name", str "OpenCode"); ("version", str version) ] );
    ]

let authenticate params =
  match string_field "methodId" params with
  | Some id when id = auth_method_id -> Ok (obj [])
  | Some id -> Error (unknown_auth_method id)
  | None -> Error (invalid_request ~field:"methodId" "methodId is required")

(* --- directories (acp/directories.ts) --- *)

let is_absolute path = String.length path > 0 && path.[0] = '/'

let parse_cwd cwd =
  if is_absolute cwd then Ok cwd
  else
    Error
      (invalid_request ~field:"cwd"
         ("cwd must be an absolute path: " ^ cwd))

let has_glob path =
  String.contains path '*' || String.contains path '?'

(* FSUtil.resolve: lexical normalization (., .., duplicate and
   trailing slashes); catalog entries and directory dedupe key on
   the resolved form, so /a/b, /a/b/ and /a/./b are one location. *)
let resolve_directory path =
  let parts =
    String.split_on_char '/' path
    |> List.fold_left
         (fun acc part ->
           match part with
           | "" | "." -> acc
           | ".." -> ( match acc with _ :: rest -> rest | [] -> [])
           | part -> part :: acc)
         []
    |> List.rev
  in
  "/" ^ String.concat "/" parts

let parse_directories ~cwd additional =
  match parse_cwd cwd with
  | Error e -> Error e
  | Ok _ -> (
      match
        List.find_opt
          (fun d -> (not (is_absolute d)) || has_glob d)
          additional
      with
      | Some invalid -> Error (invalid_additional_directory invalid)
      | None ->
          (* directories.ts: resolve each (., .., trailing slash),
             dedupe, drop the cwd root itself *)
          let root = resolve_directory cwd in
          let dedup =
            List.fold_left
              (fun acc d ->
                let d = resolve_directory d in
                if d = root || List.mem d acc then acc else acc @ [ d ])
              [] additional
          in
          Ok dedup)

(* service.ts supportedMcpServers: a server is supported iff it has
   no [type] field at all (stdio) or [type] is exactly "http";
   "sse", "acp" and any other present value (null, number, ...)
   reject the whole request before any session is created/loaded.
   A non-array mcpServers or non-object entry never reaches the
   service in the original (the SDK schema rejects it first); it
   is rejected here with the same field instead of being silently
   dropped. *)
let supported_mcp_servers params =
  let unsupported =
    Error
      (invalid_request ~field:"mcpServers"
         "Only stdio and HTTP MCP servers are supported")
  in
  match field "mcpServers" params with
  | None -> Ok []
  | Some (Json.Array servers) ->
      let supported server =
        match server with
        | Json.Object _ -> (
            match field "type" server with
            | None -> true
            | Some (Json.String "http") -> true
            | Some _ -> false)
        | _ -> false
      in
      if List.for_all supported servers then Ok servers else unsupported
  | Some _ -> unsupported

(* --- prompt content (acp/prompt.ts, content.ts subset) --- *)

type prompt_content = {
  text : string;
  files : (string * string option) list; (* uri, name *)
  synthetic : string list;
  slash : (string * string) option; (* name, args *)
}

(* prompt.ts detectSlashCommand: trim, split on any whitespace;
   "/ name" has an empty name and is not a command. *)
let detect_slash text =
  let trimmed = String.trim text in
  if trimmed = "" || trimmed.[0] <> '/' then None
  else
    let rest = String.sub trimmed 1 (String.length trimmed - 1) in
    let parts =
      let buf = Buffer.create 16 in
      let acc = ref [] in
      String.iter
        (fun c ->
          if c = ' ' || c = '\t' || c = '\n' || c = '\r' then begin
            acc := Buffer.contents buf :: !acc;
            Buffer.clear buf
          end
          else Buffer.add_char buf c)
        rest;
      List.rev (Buffer.contents buf :: !acc)
      |> List.filter (fun part -> part <> "")
    in
    if rest <> "" && (rest.[0] = ' ' || rest.[0] = '\t' || rest.[0] = '\n')
    then None
    else
      match parts with
      | [] -> None
      | name :: args -> Some (name, String.concat " " args)

(* content.ts promptContentToParts + prompt.ts prepare: audience
   assistant = synthetic (hidden from visible text), audience user
   = ignored; image data becomes a data: file; resource text is
   inlined as [path:line] + text; resource blob becomes a data:
   file; resource_link file:/zed: becomes a file, anything else a
   markdown link reference in the text; an unreadable file://
   reference degrades to the link reference. *)
let prepare_prompt blocks =
  let nonempty = function Some value when value <> "" -> Some value | _ -> None in
  let image_without_data =
    List.exists
      (fun block ->
        string_field "type" block = Some "image"
        && nonempty (string_field "data" block) = None
        && nonempty (string_field "uri" block) = None)
      blocks
  in
  if image_without_data then
    Error
      (invalid_request ~field:"prompt" "image content has no data or uri")
  else
    let basename path =
      match String.rindex_opt path '/' with
      | Some index ->
          String.sub path (index + 1) (String.length path - index - 1)
      | None -> path
    in
    let filename_from_uri uri =
      match uri with
      | None -> None
      | Some uri when String.length uri >= 5 && String.sub uri 0 5 = "data:" ->
          None
      | Some uri ->
          let path =
            match String.index_opt uri '?' with
            | Some index -> String.sub uri 0 index
            | None -> uri
          in
          let path =
            match String.index_opt path '#' with
            | Some index -> String.sub path 0 index
            | None -> path
          in
          let name = basename path in
          if name = "" then None else Some name
    in
    let link_reference name uri =
      match name with
      | Some name when name <> "" -> "[" ^ name ^ "](" ^ uri ^ ")"
      | _ -> uri
    in
    let texts = ref [] in
    let files = ref [] in
    let synthetic = ref [] in
    let add_text text = texts := text :: !texts in
    let add_file uri name = files := (uri, name) :: !files in
    let resource_link uri name =
      let starts prefix =
        String.length uri >= String.length prefix
        && String.sub uri 0 (String.length prefix) = prefix
      in
      if starts "file:" then begin
        let normalized =
          if starts "file://" then uri
          else "file://" ^ String.sub uri 5 (String.length uri - 5)
        in
        let path =
          String.sub normalized 7 (String.length normalized - 7)
        in
        let readable =
          try
            Unix.access path [ Unix.R_OK ];
            true
          with _ -> false
        in
        if readable then
          add_file normalized
            (Some
               (match name with
                | Some name when name <> "" -> name
                | _ ->
                    Option.value (filename_from_uri (Some uri))
                      ~default:"file"))
        else add_text (link_reference name uri)
      end
      else if starts "zed:" then begin
        (* zed://...?path=<decoded path> *)
        let query =
          match String.index_opt uri '?' with
          | Some index ->
              String.sub uri (index + 1) (String.length uri - index - 1)
          | None -> ""
        in
        let path =
          String.split_on_char '&' query
          |> List.find_map (fun pair ->
                 match String.index_opt pair '=' with
                 | Some index
                   when String.sub pair 0 index = "path" ->
                     Some
                       (String.sub pair (index + 1)
                          (String.length pair - index - 1))
                 | _ -> None)
        in
        match path with
        | Some path when path <> "" ->
            add_file ("file://" ^ path)
              (Some
                 (match name with
                  | Some name when name <> "" -> name
                  | _ ->
                      let base = basename path in
                      if base = "" then "file" else base))
        | _ -> add_text (link_reference name uri)
      end
      else add_text (link_reference name uri)
    in
    List.iter
      (fun block ->
        match string_field "type" block with
        | Some "text" -> (
            match string_field "text" block with
            | None -> ()
            | Some text ->
                let audience =
                  match field "annotations" block with
                  | Some annotations -> array_field "audience" annotations
                  | None -> None
                in
                (match audience with
                 | Some [ Json.String "assistant" ] ->
                     synthetic := text :: !synthetic
                 | Some [ Json.String "user" ] -> ()
                 | _ -> add_text text))
        | Some "image" -> (
            let mime =
              Option.value (string_field "mimeType" block)
                ~default:"image/png"
            in
            match nonempty (string_field "data" block) with
            | Some data ->
                add_file
                  ("data:" ^ mime ^ ";base64," ^ data)
                  (Some
                     (Option.value
                        (filename_from_uri (string_field "uri" block))
                        ~default:"image"))
            | None -> (
                match nonempty (string_field "uri" block) with
                | Some uri ->
                    resource_link uri
                      (Some
                         (Option.value (filename_from_uri (Some uri))
                            ~default:"image"))
                | None -> ()))
        | Some "resource_link" -> (
            match string_field "uri" block with
            | Some uri -> resource_link uri (string_field "name" block)
            | None -> ())
        | Some "resource" -> (
            match field "resource" block with
            | None -> ()
            | Some resource -> (
                let uri =
                  Option.value (string_field "uri" resource) ~default:""
                in
                match string_field "text" resource with
                | Some text ->
                    let label =
                      if
                        String.length uri >= 7
                        && String.sub uri 0 7 = "file://"
                      then
                        let rest =
                          String.sub uri 7 (String.length uri - 7)
                        in
                        let path, line =
                          match String.index_opt rest '#' with
                          | Some index ->
                              let frag =
                                String.sub rest (index + 1)
                                  (String.length rest - index - 1)
                              in
                              let line =
                                if
                                  String.length frag >= 2
                                  && frag.[0] = 'L'
                                then
                                  let digits =
                                    let i = ref 1 in
                                    while
                                      !i < String.length frag
                                      && frag.[!i] >= '0'
                                      && frag.[!i] <= '9'
                                    do
                                      incr i
                                    done;
                                    String.sub frag 1 (!i - 1)
                                  in
                                  if digits = "" then None else Some digits
                                else None
                              in
                              (String.sub rest 0 index, line)
                          | None -> (rest, None)
                        in
                        path
                        ^ (match line with
                           | Some line -> ":" ^ line
                           | None -> "")
                      else uri
                    in
                    add_text ("[" ^ label ^ "]\n" ^ text)
                | None -> (
                    match string_field "blob" resource with
                    | Some blob ->
                        let filename =
                          Option.value (filename_from_uri (Some uri))
                            ~default:"file"
                        in
                        let mime =
                          match nonempty (string_field "mimeType" resource) with
                          | Some mime -> mime
                          | None -> "application/octet-stream"
                        in
                        let url =
                          if
                            String.length uri >= 5
                            && String.sub uri 0 5 = "data:"
                          then uri
                          else "data:" ^ mime ^ ";base64," ^ blob
                        in
                        add_file url (Some filename)
                    | None -> ())))
        | _ -> ())
      blocks;
    let text = String.concat "\n" (List.rev !texts) in
    Ok
      {
        text;
        files = List.rev !files;
        synthetic = List.rev !synthetic;
        slash = detect_slash text;
      }

(* --- session/update notifications (acp/translate.ts, replay.ts) --- *)

let text_content text = obj [ ("type", str "text"); ("text", str text) ]

let update_notification ~session_id update =
  obj
    [
      ("jsonrpc", str "2.0");
      ("method", str "session/update");
      ("params", obj [ ("sessionId", str session_id); ("update", update) ]);
    ]

let agent_message_chunk ~message_id text =
  obj
    [
      ("sessionUpdate", str "agent_message_chunk");
      ("messageId", str message_id);
      ("content", text_content text);
    ]

let user_message_chunk ~message_id text =
  obj
    [
      ("sessionUpdate", str "user_message_chunk");
      ("messageId", str message_id);
      ("content", text_content text);
    ]

(* translate.ts reasoningMessageID *)
let reasoning_message_id message_id ordinal =
  Printf.sprintf "%s:reasoning:%d" message_id ordinal

let agent_thought_chunk ~message_id ~ordinal text =
  obj
    [
      ("sessionUpdate", str "agent_thought_chunk");
      ("messageId", str (reasoning_message_id message_id ordinal));
      ("content", text_content text);
    ]

let tool_call ~tool_call_id ~title ?kind ?status ?raw_input () =
  obj
    ([
       ("sessionUpdate", str "tool_call");
       ("toolCallId", str tool_call_id);
       ("title", str title);
     ]
    |> opt_field "kind" (Option.map str kind)
    |> opt_field "status" (Option.map str status)
    |> opt_field "rawInput" raw_input)

let tool_call_update ~tool_call_id ?status ?content ?raw_output () =
  obj
    ([
       ("sessionUpdate", str "tool_call_update");
       ("toolCallId", str tool_call_id);
     ]
    |> opt_field "status" (Option.map str status)
    |> opt_field "content" content
    |> opt_field "rawOutput" raw_output)

let session_info_update ?title ?meta () =
  obj
    ([ ("sessionUpdate", str "session_info_update") ]
    |> opt_field "title" (Option.map str title)
    |> opt_field "_meta" meta)

(* turn.ts sendUsageUpdate: used = TokenUsage.total(last step),
   size = model limit.context, cost.amount = session cost +
   subagent sessions' cost, currency USD. Sent at settle, before
   the prompt response; skipped when used or size is 0/absent. *)
let usage_update ~used ~size ~cost =
  obj
    [
      ("sessionUpdate", str "usage_update");
      ("used", int used);
      ("size", int size);
      ( "cost",
        obj
          [
            ("amount", Json.Number (Printf.sprintf "%g" cost));
            ("currency", str "USD");
          ] );
    ]

(* TokenUsage.total over one step's recorded tokens *)
let tokens_total (tokens : Message.tokens) =
  tokens.input +. tokens.output +. tokens.reasoning +. tokens.cache_read
  +. tokens.cache_write

(* --- prompt response (translate.ts response/resolveStopReason) --- *)

type usage = {
  input_tokens : int;
  output_tokens : int;
  reasoning_tokens : int;
  cache_read_tokens : int;
  cache_write_tokens : int;
}

let usage_json usage =
  let total =
    usage.input_tokens + usage.output_tokens + usage.reasoning_tokens
    + usage.cache_read_tokens + usage.cache_write_tokens
  in
  obj
    ([
       ("inputTokens", int usage.input_tokens);
       ("outputTokens", int usage.output_tokens);
       ("totalTokens", int total);
     ]
    |> opt_field "thoughtTokens"
         (if usage.reasoning_tokens > 0 then Some (int usage.reasoning_tokens)
          else None)
    |> opt_field "cachedReadTokens"
         (if usage.cache_read_tokens > 0 then Some (int usage.cache_read_tokens)
          else None)
    |> opt_field "cachedWriteTokens"
         (if usage.cache_write_tokens > 0 then
            Some (int usage.cache_write_tokens)
          else None))

type terminal = Succeeded | Interrupted | Failed

let stop_reason ~terminal ?finish ?error () =
  if terminal = Interrupted || error = Some "aborted" then "cancelled"
  else if finish = Some "length" then "max_tokens"
  else if finish = Some "content-filter"
          || error = Some "provider.content-filter"
  then "refusal"
  else "end_turn"

let prompt_response ~terminal ?finish ?error ?usage () =
  obj
    ([ ("stopReason", str (stop_reason ~terminal ?finish ?error ())) ]
    |> opt_field "usage" (Option.map usage_json usage)
    |> fun fields -> fields @ [ ("_meta", obj []) ])

(* --- server state and dispatch --- *)

type attached = {
  session : Session.t;
  cwd : string;
  additional_directories : string list;
  mutable prompted : bool;
  mutable cancelled : bool;
}

(* The prompt turn seam: given the session and prepared prompt, emit
   session/update values through [emit] and return the prompt
   response JSON (see prompt_response) or an rpc_error. *)
type turn =
  session_id:string ->
  prompt:prompt_content ->
  emit:(Json.t -> unit) ->
  (Json.t, rpc_error) result

(* acp/catalog.ts Catalog + config-option.ts: models/modes the
   client can pick from. The catalog is location-scoped: the host
   wires [catalog_for] (cli.ml) to load it for a session cwd, and
   entries are cached per resolved cwd like catalog.ts. The plain
   [catalog] seam stays for tests that inject a fixed catalog;
   with no [catalog_for] there is no location and no NotReady
   gate, matching the injected config_options seam. *)
type catalog_model = {
  provider_id : string;
  provider_name : string;
  model_id : string;
  model_name : string;
  variants : string list;
}

type catalog_mode = {
  mode_id : string;
  mode_name : string;
  mode_description : string option;
}

type catalog = {
  models : catalog_model list;
  modes : catalog_mode list;
  default_model : (string * string) option;
  default_mode : string option;
  commands : (string * string) list;
  skills : (string * string) list;
}

let empty_catalog =
  { models = []; modes = []; default_model = None; default_mode = None;
    commands = []; skills = [] }

type server = {
  version : string;
  catalog : unit -> catalog;
  (* catalog.ts Interface.get/reload, host-wired per location. *)
  catalog_for : (cwd:string -> (catalog, rpc_error) result) option;
  catalog_entries : (string, catalog) Hashtbl.t;
  catalog_mutex : Mutex.t;
  (* catalog.ts poll: retry a NotReady load every 25ms for up to
     5s while a cold location activates. *)
  catalog_poll_spacing : float;
  catalog_poll_budget : float;
  store : Session_store.t;
  attached : (string, attached) Hashtbl.t;
  mutable capabilities : capabilities;
  config_options : attached -> Json.t list;
  turn : turn;
  (* Server->client request channel (elicitation/create), installed
     by serve_stdio: writes the request, reads until the matching
     response, queues interleaved client messages. *)
  mutable request_client :
    (string -> Json.t -> (Json.t, rpc_error) result) option;
  (* Notification sink installed by handle while dispatching, so a
     turn can emit ext notifications (child_update) live in order
     with session/update notifications. *)
  mutable current_emit : (Json.t -> unit) option;
  (* Background consumer (turn.ts handoff/followBackground): work
     that outlives the root turn -- background children, shells and
     the turns their notices wake -- still reaches the client.
     serve_stdio installs the raw notification writer here; emits
     with no dispatch in flight go straight to the wire instead of
     being dropped. [emit_mutex] serializes the dispatch buffer
     against background writers so a notification cannot land in a
     buffer whose response was already written. *)
  mutable background_write : (Json.t -> unit) option;
  emit_mutex : Mutex.t;
  mutable next_request_id : int;
  (* Notifications the original sends after the response
     (available_commands_update / config_option_update on attach). *)
  mutable after_response : Json.t list;
  (* _session/steering handler installed by the host: admit the
     prepared prompt as a steer inbox item (resume:false);
     returns false when no turn is running. *)
  mutable steer_handler : (string -> prompt_content -> bool) option;
  (* Host persistence (service.ts talks to the server store, never
     a private one): cli wires the shared DB-backed store plus a
     per-operation persist, so list/load/delete survive restarts
     and a delete cannot resurrect at exit. *)
  persist : Session.t -> unit;
  db : Sqlite_store.t option;
  (* session/cancel + close interrupt the running turn
     (turn.ts cancel/close -> session.interrupt). *)
  mutable cancel_handler : (string -> unit) option;
  (* turn.ts FiberMap: one active prompt per session; a second
     concurrent prompt fails instead of queueing behind dispatch. *)
  active_prompts : (string, unit) Hashtbl.t;
  state_mutex : Mutex.t;
  (* Per-dispatch context keyed by thread: concurrent requests
     (prompt + cancel/steer/other session) each own their emit
     sink and after-response queue instead of sharing globals. *)
  dispatches : (int, (Json.t -> unit) * Json.t list ref) Hashtbl.t;
}

let create_server ?(version = default_version) ?(config_options = fun _ -> [])
    ?(catalog = fun () -> empty_catalog) ?catalog_for
    ?(catalog_poll = (0.025, 5.0)) ?store ?(persist = fun _ -> ()) ?db ~turn
    () =
  {
    version;
    catalog;
    catalog_for;
    catalog_entries = Hashtbl.create 8;
    catalog_mutex = Mutex.create ();
    catalog_poll_spacing = fst catalog_poll;
    catalog_poll_budget = snd catalog_poll;
    store = Option.value store ~default:(Session_store.create_store ());
    attached = Hashtbl.create 16;
    capabilities = no_capabilities;
    config_options;
    turn;
    request_client = None;
    current_emit = None;
    background_write = None;
    emit_mutex = Mutex.create ();
    next_request_id = 1;
    after_response = [];
    steer_handler = None;
    persist;
    db;
    cancel_handler = None;
    active_prompts = Hashtbl.create 8;
    state_mutex = Mutex.create ();
    dispatches = Hashtbl.create 8;
  }

let with_state server f =
  Mutex.lock server.state_mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock server.state_mutex) f

(* catalog.ts read: no enabled models (or no default among them)
   is NotReady(models); no primary agents is NotReady(agents).
   Models are checked first. The host returns the location's raw
   lists; readiness is decided here, once. *)
let catalog_ready catalog =
  if catalog.models = [] then Error (catalog_not_ready Models)
  else if catalog.modes = [] then Error (catalog_not_ready Agents)
  else Ok catalog

(* catalog.ts load: poll while NotReady (a cold location lists no
   plugins/models until activation finishes), 25ms spaced for up
   to 5s. Other load failures surface immediately. *)
let load_catalog server cwd =
  match server.catalog_for with
  | None -> Ok (server.catalog ())
  | Some catalog_for ->
      let deadline = Unix.gettimeofday () +. server.catalog_poll_budget in
      let rec attempt () =
        let result =
          match catalog_for ~cwd with
          | Ok catalog -> catalog_ready catalog
          | Error _ as error -> error
        in
        match result with
        | Error error
          when is_catalog_not_ready error
               && Unix.gettimeofday () < deadline ->
            Unix.sleepf server.catalog_poll_spacing;
            attempt ()
        | result -> result
      in
      attempt ()

(* catalog.ts entry/get: one cached entry per resolved cwd; a
   failed first load is not cached, so the next request retries
   the whole load. The load runs under the catalog mutex (the
   original coalesces concurrent loads of one location behind a
   single Deferred; serializing all locations is the simple
   equivalent at ACP request rates). *)
let get_catalog server cwd =
  match server.catalog_for with
  | None -> Ok (server.catalog ())
  | Some _ ->
      let key = resolve_directory cwd in
      Mutex.lock server.catalog_mutex;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock server.catalog_mutex)
        (fun () ->
          match Hashtbl.find_opt server.catalog_entries key with
          | Some catalog -> Ok catalog
          | None -> (
              match load_catalog server cwd with
              | Ok catalog ->
                  Hashtbl.replace server.catalog_entries key catalog;
                  Ok catalog
              | Error _ as error -> error))

(* catalog.ts reload (service.ts withReload): re-read the location
   after an invalid model/mode/effort selection. A failed reload
   keeps the previous entry and is ignored, so the retried
   selection fails against the old catalog exactly as the
   original; with no previous entry the load error propagates. *)
let reload_catalog server cwd =
  match server.catalog_for with
  | None -> Ok (server.catalog ())
  | Some _ ->
      let key = resolve_directory cwd in
      Mutex.lock server.catalog_mutex;
      Fun.protect
        ~finally:(fun () -> Mutex.unlock server.catalog_mutex)
        (fun () ->
          match load_catalog server cwd with
          | Ok catalog ->
              Hashtbl.replace server.catalog_entries key catalog;
              Ok catalog
          | Error _ as error -> (
              match Hashtbl.find_opt server.catalog_entries key with
              | Some catalog -> Ok catalog
              | None -> error))

(* elicitation/create round trip (acp/elicitation.ts ask): only
   when the client advertised form elicitation and a stdio channel
   is installed. *)
let elicit server params =
  if not server.capabilities.form_elicitation then
    Error (internal_error "form elicitation not supported by client")
  else
    match server.request_client with
    | None -> Error (internal_error "no ACP client channel")
    | Some request -> request "elicitation/create" params

(* session/request_permission round trip (acp/permission.ts ask +
   acp/tool.ts pendingToolCall/toLocations): options
   once/always/reject (always only when the ask carries save
   patterns); the toolCall is pending with kind/title/locations/
   rawInput derived from the invoking tool call, and diff content
   previews for edit/write/patch (permissionPreviews: patch hunks
   derived from disk, edit/write from the input against disk).
   Without a tool call the action stands in as the tool name and
   rawInput/name are omitted, locations fall back to the ask
   resources for path actions. Preview failures drop the preview,
   never the ask (Effect.orElseSucceed []). *)

let canonical_name name =
  match String.lowercase_ascii name with
  | "bash" -> "shell"
  | "task" -> "subagent"
  | "apply_patch" -> "patch"
  | name -> name

let permission_kind action =
  match canonical_name action with
  | "shell" -> "execute"
  | "webfetch" -> "fetch"
  | "edit" | "patch" | "write" -> "edit"
  | "grep" | "glob" | "context" | "context7_resolve_library_id"
  | "context7_get_library_docs" ->
      "search"
  | "read" -> "read"
  | "subagent" -> "think"
  | _ -> "other"

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value ->
      Json.Number
        (if Float.is_integer value && Float.abs value < 1e15 then
           Printf.sprintf "%.0f" value
         else Printf.sprintf "%g" value)
  | Message.String value -> Json.String value
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (key, value) -> (key, json_of_message value)) fields)

let input_string input name =
  match input with
  | Some (Message.Object fields) -> (
      match List.assoc_opt name fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | _ -> None

let absolute_path ~cwd path =
  if Filename.is_relative path then Filename.concat cwd path else path

let read_file_opt path =
  try
    let channel = open_in_bin path in
    let contents =
      really_input_string channel (in_channel_length channel)
    in
    close_in channel;
    Some contents
  with Sys_error _ | End_of_file -> None

type preview = { path : string; old_text : string option; new_text : string }

let diff_json preview =
  obj
    [
      ("type", str "diff");
      ("path", str preview.path);
      ( "oldText",
        match preview.old_text with
        | Some text -> str text
        | None -> Json.Null );
      ("newText", str preview.new_text);
    ]

(* diff package parsePatch/applyPatch/reversePatch, as far as
   acp/permission.ts uses them: unified hunks applied exactly
   (context and removed lines must match), "\ No newline at end
   of file" honoured. A patch with no hunks does not parse. *)
type patch_line = { sign : char; line_text : string; newline : bool }

type patch_hunk = {
  old_start : int;
  old_lines : int;
  new_start : int;
  new_lines : int;
  lines : patch_line list;
}

let split_text_lines text =
  if text = "" then []
  else
    let parts = String.split_on_char '\n' text in
    let rec go = function
      | [] -> []
      | [ last ] -> if last = "" then [] else [ (last, false) ]
      | part :: rest -> (part, true) :: go rest
    in
    go parts

let join_text_lines lines =
  String.concat ""
    (List.map (fun (text, newline) -> text ^ if newline then "\n" else "") lines)

let parse_patch patch =
  let raw_lines = String.split_on_char '\n' patch in
  let parse_range text =
    match String.split_on_char ',' text with
    | [ start ] ->
        Option.map (fun start -> (start, 1)) (int_of_string_opt start)
    | [ start; count ] -> (
        match (int_of_string_opt start, int_of_string_opt count) with
        | Some start, Some count -> Some (start, count)
        | _ -> None)
    | _ -> None
  in
  let parse_header line =
    (* @@ -old[,count] +new[,count] @@ *)
    if String.length line < 4 || String.sub line 0 3 <> "@@ " then None
    else
      match String.split_on_char ' ' line with
      | "@@" :: old :: new_ :: "@@" :: _
        when String.length old > 1
             && old.[0] = '-'
             && String.length new_ > 1
             && new_.[0] = '+' -> (
          match
            ( parse_range (String.sub old 1 (String.length old - 1)),
              parse_range (String.sub new_ 1 (String.length new_ - 1)) )
          with
          | Some (old_start, old_lines), Some (new_start, new_lines) ->
              Some (old_start, old_lines, new_start, new_lines)
          | _ -> None)
      | _ -> None
  in
  let rec collect hunks current = function
    | [] ->
        List.rev
          (match current with
           | Some (header, lines) -> (header, List.rev lines) :: hunks
           | None -> hunks)
    | line :: rest -> (
        match parse_header line with
        | Some header ->
            let hunks =
              match current with
              | Some (previous, lines) -> (previous, List.rev lines) :: hunks
              | None -> hunks
            in
            collect hunks (Some (header, [])) rest
        | None -> (
            match current with
            | None -> collect hunks None rest
            | Some (header, lines) ->
                if line = "\\ No newline at end of file" then
                  match lines with
                  | last :: earlier ->
                      collect hunks
                        (Some (header, { last with newline = false } :: earlier))
                        rest
                  | [] -> collect hunks current rest
                else if line = "" then
                  (* A bare empty line is a context line for "" in
                     patches that strip the leading space; the final
                     split artefact after a trailing newline is not. *)
                  if rest = [] then collect hunks current rest
                  else
                    collect hunks
                      (Some
                         ( header,
                           { sign = ' '; line_text = ""; newline = true } :: lines ))
                      rest
                else
                  let sign = line.[0] in
                  if sign = ' ' || sign = '+' || sign = '-' then
                    collect hunks
                      (Some
                         ( header,
                           {
                             sign;
                             line_text =
                               String.sub line 1 (String.length line - 1);
                             newline = true;
                           }
                           :: lines ))
                      rest
                  else collect hunks current rest))
  in
  match collect [] None raw_lines with
  | [] -> None
  | hunks ->
      Some
        (List.map
           (fun ((old_start, old_lines, new_start, new_lines), lines) ->
             { old_start; old_lines; new_start; new_lines; lines })
           hunks)

let reverse_patch hunks =
  List.map
    (fun hunk ->
      {
        old_start = hunk.new_start;
        old_lines = hunk.new_lines;
        new_start = hunk.old_start;
        new_lines = hunk.old_lines;
        lines =
          List.map
            (fun line ->
              {
                line with
                sign =
                  (match line.sign with
                   | '+' -> '-'
                   | '-' -> '+'
                   | sign -> sign);
              })
            hunk.lines;
      })
    hunks

let apply_patch text hunks =
  let source = Array.of_list (split_text_lines text) in
  let total = Array.length source in
  let rec go cursor offset = function
    | [] ->
        Some
          (join_text_lines
             (List.init (total - cursor) (fun i -> source.(cursor + i))))
    | hunk :: rest ->
        let index =
          (if hunk.old_lines = 0 then hunk.old_start
           else hunk.old_start - 1)
          + offset
        in
        if index < cursor || index > total then None
        else
          let expected =
            List.filter (fun line -> line.sign <> '+') hunk.lines
          in
          if List.length expected <> hunk.old_lines then None
          else if index + hunk.old_lines > total then None
          else if
            not
              (List.for_all2
                 (fun line (source_text, _) -> line.line_text = source_text)
                 expected
                 (List.init hunk.old_lines (fun i -> source.(index + i))))
          then None
          else
            let produced =
              List.filter_map
                (fun line ->
                  if line.sign = '-' then None
                  else Some (line.line_text, line.newline))
                hunk.lines
            in
            if List.length produced <> hunk.new_lines then None
            else
              let before =
                List.init (index - cursor) (fun i -> source.(cursor + i))
              in
              match
                go (index + hunk.old_lines)
                  (offset + hunk.new_lines - hunk.old_lines)
                  rest
              with
              | None -> None
              | Some tail ->
                  Some (join_text_lines (before @ produced) ^ tail)
  in
  go 0 0 hunks

let patch_ranges hunks =
  String.concat " "
    (List.map
       (fun hunk ->
         Printf.sprintf "%d,%d,%d,%d" hunk.old_start hunk.old_lines
           hunk.new_start hunk.new_lines)
       hunks)

(* FileDiff.Info[] decode (schema/file-diff.ts): the whole array
   must decode or there are no files. *)
type file_diff = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : string;
}

let decode_file_diffs value =
  match value with
  | Some (Message.Array items) ->
      let decode = function
        | Message.Object fields -> (
            let string key =
              match List.assoc_opt key fields with
              | Some (Message.String value) -> Some value
              | _ -> None
            in
            let count key =
              match List.assoc_opt key fields with
              | Some (Message.Int n) when n >= 0 -> Some n
              | _ -> None
            in
            match
              ( string "file",
                string "patch",
                count "additions",
                count "deletions",
                string "status" )
            with
            | Some file, Some patch, Some additions, Some deletions,
              Some (("added" | "deleted" | "modified") as status) ->
                Some { file; patch; additions; deletions; status }
            | _ -> None)
        | _ -> None
      in
      let decoded = List.map decode items in
      if List.exists Option.is_none decoded then []
      else List.filter_map Fun.id decoded
  | _ -> []

let patch_previews ~cwd input =
  match input_string input "patchText" with
  | None -> []
  | Some patch_text -> (
      match Tool_patch.parse patch_text with
      | Error _ -> []
      | Ok hunks ->
          List.filter_map
            (fun hunk ->
              match hunk with
              | Tool_patch.Add { path; contents } ->
                  Some
                    {
                      path = absolute_path ~cwd path;
                      old_text = None;
                      new_text = contents;
                    }
              | Tool_patch.Delete { path } ->
                  let absolute = absolute_path ~cwd path in
                  Option.map
                    (fun old_text ->
                      { path = absolute; old_text = Some old_text; new_text = "" })
                    (read_file_opt absolute)
              | Tool_patch.Update { path; move_path; chunks } ->
                  let absolute = absolute_path ~cwd path in
                  (match read_file_opt absolute with
                   | None -> None
                   | Some old_text -> (
                       match Tool_patch.derive path chunks old_text with
                       | Error _ -> None
                       | Ok (new_text, _) ->
                           Some
                             {
                               path =
                                 (match move_path with
                                  | Some move -> absolute_path ~cwd move
                                  | None -> absolute);
                               old_text = Some old_text;
                               new_text;
                             })))
            hunks)

(* acp/permission.ts permissionPreviews: patch previews come from
   its hunks; every other tool's previews come from the ask's
   metadata.files applied to what is on disk (added: oldText null;
   a file that cannot be read or a patch that does not apply
   drops that preview, never the ask). *)
let permission_previews ~cwd tool_name input files =
  if canonical_name tool_name = "patch" then patch_previews ~cwd input
  else
    decode_file_diffs files
    |> List.filter_map (fun diff ->
           let path = absolute_path ~cwd diff.file in
           let old_text =
             if diff.status = "added" then Some None
             else Option.map Option.some (read_file_opt path)
           in
           match old_text with
           | None -> None
           | Some old_text -> (
               match parse_patch diff.patch with
               | None -> None
               | Some hunks -> (
                   match
                     apply_patch (Option.value old_text ~default:"") hunks
                   with
                   | None -> None
                   | Some new_text -> Some { path; old_text; new_text })))

let permission_title tool_name input previews =
  if List.length previews > 1 then
    Some (Printf.sprintf "%d files" (List.length previews))
  else
    match canonical_name tool_name with
    | "external_directory" -> (
        match input_string input "description" with
        | Some _ as value -> value
        | None -> (
            match input_string input "command" with
            | Some _ as value -> value
            | None -> input_string input "parentDir"))
    | "webfetch" -> input_string input "url"
    | "websearch" -> input_string input "query"
    | "grep" | "glob" -> input_string input "pattern"
    | "read" | "edit" | "write" | "patch" -> (
        match input_string input "path" with
        | Some _ as value -> value
        | None -> (
            match input_string input "filePath" with
            | Some _ as value -> value
            | None ->
                Option.map (fun preview -> preview.path)
                  (List.nth_opt previews 0)))
    | _ -> None

let locations_of_paths ~cwd paths =
  paths
  |> List.filter_map (fun path ->
         match path with
         | Some path when path <> "" -> Some (absolute_path ~cwd path)
         | _ -> None)
  |> List.sort_uniq String.compare
  |> List.map (fun path -> obj [ ("path", str path) ])

let permission_locations ~cwd tool_name input (request : Permission.request) =
  let from_input =
    match canonical_name tool_name with
    | "shell" ->
        let workdir =
          match input_string input "workdir" with
          | Some _ as value -> value
          | None -> (
              match input_string input "cwd" with
              | Some _ as value -> value
              | None -> Some cwd)
        in
        locations_of_paths ~cwd [ workdir ]
    | "read" | "edit" | "write" ->
        let path =
          match input_string input "path" with
          | Some _ as value -> value
          | None -> input_string input "filePath"
        in
        locations_of_paths ~cwd [ path ]
    | "patch" -> (
        match input_string input "patchText" with
        | None -> []
        | Some patch_text -> (
            match Tool_patch.parse patch_text with
            | Error _ -> []
            | Ok hunks ->
                locations_of_paths ~cwd
                  (List.concat_map
                     (fun hunk ->
                       match hunk with
                       | Tool_patch.Add { path; _ } -> [ Some path ]
                       | Tool_patch.Delete { path } -> [ Some path ]
                       | Tool_patch.Update { path; move_path; _ } ->
                           [ Some path; move_path ])
                     hunks)))
    | "external_directory" ->
        locations_of_paths ~cwd [ input_string input "filepath" ]
    | "grep" | "glob" | "context" | "context7_resolve_library_id"
    | "context7_get_library_docs" ->
        locations_of_paths ~cwd [ input_string input "path" ]
    | _ -> []
  in
  if
    from_input <> []
    || not
         (List.mem request.action [ "read"; "edit"; "external_directory" ])
  then from_input
  else
    request.resources
    |> List.filter_map (fun resource ->
           let path =
             if
               String.length resource >= 2
               && String.sub resource (String.length resource - 2) 2
                  = "/*"
             then String.sub resource 0 (String.length resource - 2)
             else resource
           in
           if
             path = ""
             || String.contains path '*'
             || String.contains path '?'
           then None
           else Some path)
    |> List.map Option.some
    |> locations_of_paths ~cwd

(* --- child sessions (acp/child.ts) --- *)

let child_update_method = "opencode/session/child_update"
let child_meta_key = "opencode/child-session"

type child_session = {
  child_id : string;
  parent_id : string;
  depth : int;
  child_title : string option;
}

let child_meta child =
  obj
    [
      ( child_meta_key,
        obj
          ([
             ("id", str child.child_id);
             ("parentID", str child.parent_id);
             ("depth", int child.depth);
           ]
          |> opt_field "title" (Option.map str child.child_title)) );
    ]

let child_tool_call_id child id =
  match child with Some child -> child.child_id ^ ":" ^ id | None -> id

let child_prefix_title child value =
  match child with
  | Some { child_title = Some title; _ } -> title ^ ": " ^ value
  | _ -> value

(* child.ts project: _meta gains the child identity; tool calls get
   the child-scoped id and title prefix. *)
let child_project child update =
  match update with
  | Json.Object fields ->
      let meta =
        match List.assoc_opt "_meta" fields with
        | Some (Json.Object existing) ->
            Json.Object
              (existing
              @ (match child_meta child with
                 | Json.Object extra -> extra
                 | _ -> []))
        | _ -> child_meta child
      in
      let is_tool =
        match List.assoc_opt "sessionUpdate" fields with
        | Some (Json.String ("tool_call" | "tool_call_update")) -> true
        | _ -> false
      in
      Json.Object
        (List.map
           (fun (key, value) ->
             match (key, value) with
             | "_meta", _ -> (key, meta)
             | "toolCallId", Json.String id when is_tool ->
                 (key, str (child_tool_call_id (Some child) id))
             | "title", Json.String title when is_tool ->
                 (key, str (child_prefix_title (Some child) title))
             | _ -> (key, value))
           fields
        @ if List.mem_assoc "_meta" fields then [] else [ ("_meta", meta) ])
  | other -> other

let permission_params ?child ~cwd (request : Permission.request) =
  let option option_id kind name =
    obj
      [
        ("optionId", str option_id);
        ("kind", str kind);
        ("name", str name);
      ]
  in
  let options =
    option "once" "allow_once" "Allow once"
    :: (match request.save with
        | Some (_ :: _) ->
            [ option "always" "allow_always" "Always allow" ]
        | _ -> [])
    @ [ option "reject" "reject_once" "Reject" ]
  in
  let tool_call_id =
    child_tool_call_id child
      (match request.source with
       | Some source -> source.Permission.id
       | None -> request.id)
  in
  let tool_name = Option.value request.tool_name ~default:request.action in
  let input = request.tool_input in
  let previews = permission_previews ~cwd tool_name input request.files in
  (* tool.ts toolTitle: shell titles are the command; otherwise the
     permission title, else the tool name. *)
  let title =
    if canonical_name tool_name = "shell" then
      match input_string input "command" with
      | Some _ as value -> value
      | None -> (
          match input_string input "cmd" with
          | Some _ as value -> value
          | None -> Some tool_name)
    else
      match permission_title tool_name input previews with
      | Some _ as value -> value
      | None -> Some tool_name
  in
  let raw_input =
    match input with
    | None -> None
    | Some (Message.Object fields) ->
        if
          canonical_name tool_name = "shell"
          && List.assoc_opt "cwd" fields = None
          && List.assoc_opt "workdir" fields = None
        then
          Some
            (json_of_message
               (Message.Object (fields @ [ ("cwd", Message.String cwd) ])))
        else Some (json_of_message (Message.Object fields))
    | Some other -> Some (json_of_message other)
  in
  obj
    [
      ("sessionId", str request.session_id);
      ( "toolCall",
        obj
          ([ ("toolCallId", str tool_call_id) ]
          @ (match request.tool_name with
             | Some name -> [ ("name", str name) ]
             | None -> [])
          @ (match title with
             | Some title ->
                 [ ("title", str (child_prefix_title child title)) ]
             | None -> (match child with
                        | Some { child_title = Some title; _ } ->
                            [ ("title", str title) ]
                        | _ -> []))
          @ [
              ("kind", str (permission_kind tool_name));
              ("status", str "pending");
              ( "locations",
                arr (permission_locations ~cwd tool_name input request) );
            ]
          @ (if previews = [] then []
             else [ ("content", arr (List.map diff_json previews)) ])
          @
          (match (request.tool_name, raw_input) with
           | Some _, Some raw -> [ ("rawInput", raw) ]
           | _ -> [])
          @
          match child with
          | Some child -> [ ("_meta", child_meta child) ]
          | None -> []) );
      ("options", arr options);
    ]

(* acp/tool.ts pending/running/completed/error tool updates. *)
let tool_title tool_name input =
  if canonical_name tool_name = "shell" then
    match input_string input "command" with
    | Some _ as value -> value
    | None -> (
        match input_string input "cmd" with
        | Some _ as value -> value
        | None -> Some tool_name)
  else Some tool_name

let tool_locations ~cwd tool_name input =
  let request =
    Permission.make_request ~session_id:"" ~action:tool_name ~resources:[]
      ()
  in
  permission_locations ~cwd tool_name input request

let raw_input_json ~cwd tool_name input =
  match input with
  | Some (Message.Object fields) ->
      if
        canonical_name tool_name = "shell"
        && List.assoc_opt "cwd" fields = None
        && List.assoc_opt "workdir" fields = None
      then
        json_of_message
          (Message.Object (fields @ [ ("cwd", Message.String cwd) ]))
      else json_of_message (Message.Object fields)
  | Some other -> json_of_message other
  | None -> obj []

let pending_tool_call ~cwd ~tool_call_id ~tool_name ~input =
  obj
    ([ ("sessionUpdate", str "tool_call");
       ("toolCallId", str tool_call_id);
       ("name", str tool_name) ]
    @ (match tool_title tool_name input with
       | Some title -> [ ("title", str title) ]
       | None -> [])
    @ [
        ("kind", str (permission_kind tool_name));
        ("status", str "pending");
        ("locations", arr (tool_locations ~cwd tool_name input));
        ("rawInput", raw_input_json ~cwd tool_name input);
      ])

let running_tool_update ~cwd ~tool_call_id ~tool_name ~input =
  obj
    ([ ("sessionUpdate", str "tool_call_update");
       ("toolCallId", str tool_call_id);
       ("status", str "in_progress");
       ("kind", str (permission_kind tool_name)) ]
    @ (match tool_title tool_name input with
       | Some title -> [ ("title", str title) ]
       | None -> [])
    @ [
        ("locations", arr (tool_locations ~cwd tool_name input));
        ("rawInput", raw_input_json ~cwd tool_name input);
      ])

(* mini/tool.ts readDisplayText. *)
let read_display_text text =
  if text = "" || text.[0] <> '{' then None
  else
    match Json.parse text with
    | Error _ -> None
    | Ok envelope -> (
        match (Json.find "content" envelope, Json.find "type" envelope, Json.find "encoding" envelope) with
        | Some (Json.String content), Some (Json.String "text-page"), _
        | Some (Json.String content), _, Some (Json.String "utf8") ->
            Some content
        | _ -> (
            match Json.find "entries" envelope with
            | Some (Json.Array entries) ->
                Some
                  (entries
                  |> List.filter_map (function
                       | Json.String entry -> Some entry
                       | Json.Object _ as entry -> (
                           match Json.find "path" entry with
                           | Some (Json.String path) -> Some path
                           | _ -> None)
                       | _ -> None)
                  |> String.concat "\n")
            | _ -> None))

(* tool.ts toolContent: text parts and data-URI images. *)
let tool_content_json content =
  List.filter_map
    (fun part ->
      match part with
      | Message.ToolText { text } ->
          Some
            (obj
               [
                 ("type", str "content");
                 ("content", text_content text);
               ])
      | Message.ToolFile { uri; mime; _ } ->
          let prefix = "data:" in
          if
            String.length uri > String.length prefix
            && String.sub uri 0 (String.length prefix) = prefix
            && String.length mime >= 6
            && String.sub mime 0 6 = "image/"
          then
            match String.index_opt uri ',' with
            | Some comma ->
                Some
                  (obj
                     [
                       ("type", str "content");
                       ( "content",
                         obj
                           [
                             ("type", str "image");
                             ("mimeType", str mime);
                             ( "data",
                               str
                                 (String.sub uri (comma + 1)
                                    (String.length uri - comma - 1)) );
                           ] );
                     ])
            | None -> None
          else None)
    content

let metadata_json metadata =
  Option.map
    (fun fields -> json_of_message (Message.Object fields))
    metadata

let completed_tool_update ~cwd ~tool_call_id ~tool_name ~input ~metadata
    ~content =
  let normalized = tool_content_json content in
  let first_text =
    List.find_map
      (function Message.ToolText { text } -> Some text | _ -> None)
      content
  in
  let read =
    if canonical_name tool_name = "read" then
      Option.bind first_text read_display_text
    else None
  in
  let is_image part =
    match Json.find "content" part with
    | Some content -> Json.find "type" content = Some (Json.String "image")
    | None -> false
  in
  let images = List.filter is_image normalized in
  let primary =
    match read with
    | Some text ->
        [
          obj
            [ ("type", str "content"); ("content", text_content text) ];
        ]
    | None -> List.filter (fun part -> not (is_image part)) normalized
  in
  obj
    [
      ("sessionUpdate", str "tool_call_update");
      ("toolCallId", str tool_call_id);
      ("status", str "completed");
      ("locations", arr (tool_locations ~cwd tool_name input));
      ("content", arr (primary @ images));
      ( "rawOutput",
        obj
          (match metadata_json metadata with
           | Some metadata -> [ ("metadata", metadata) ]
           | None -> []) );
    ]

let error_tool_update ~cwd ~tool_call_id ~tool_name ~input ~metadata
    ~content ~error =
  obj
    ([ ("sessionUpdate", str "tool_call_update");
       ("toolCallId", str tool_call_id);
       ("status", str "failed");
       ("kind", str (permission_kind tool_name)) ]
    @ (match tool_title tool_name input with
       | Some title -> [ ("title", str title) ]
       | None -> [])
    @ [
        ("locations", arr (tool_locations ~cwd tool_name input));
        ("rawInput", raw_input_json ~cwd tool_name input);
        ( "content",
          arr
            (tool_content_json content
            @ [
                obj
                  [
                    ("type", str "content");
                    ("content", text_content error);
                  ];
              ]) );
        ( "rawOutput",
          obj
            ((match metadata_json metadata with
              | Some metadata -> [ ("metadata", metadata) ]
              | None -> [])
            @ [ ("error", str error) ]) );
      ])

type diff_source = {
  tool_name : string;
  input : Message.json option;
  metadata : (string * Message.json) list option;
}

(* acp/permission.ts withCompletedDiffs: a completed call's
   metadata.files become diff content by reversing each recorded
   patch against the file now on disk. A script's changes are
   left alone (some have no diff, a file can change more than
   once); patch-tool diffs trimmed by core are rebuilt from its
   hunks when the ranges agree. Anything that cannot be rebuilt
   drops that diff, never the update. *)
let with_completed_diffs ~cwd source update =
  match Json.find "sessionUpdate" update with
  | Some (Json.String "tool_call_update")
    when canonical_name source.tool_name <> "execute" ->
      let files =
        decode_file_diffs
          (Option.bind source.metadata (List.assoc_opt "files"))
      in
      let hunks =
        if canonical_name source.tool_name = "patch" then
          match input_string source.input "patchText" with
          | Some patch_text -> (
              match Tool_patch.parse patch_text with
              | Ok hunks -> hunks
              | Error _ -> [])
          | None -> []
        else []
      in
      let diffs =
        List.filter_map
          (fun (diff : file_diff) ->
            let path = absolute_path ~cwd diff.file in
            let new_text =
              if diff.status = "deleted" then Some ""
              else read_file_opt path
            in
            match new_text with
            | None -> None
            | Some new_text ->
                if diff.status = "added" then
                  Some { path; old_text = None; new_text }
                else
                  match parse_patch diff.patch with
                  | None -> None
                  | Some recorded -> (
                      match apply_patch new_text (reverse_patch recorded) with
                      | Some old_text ->
                          Some { path; old_text = Some old_text; new_text }
                      | None ->
                          let hunk =
                            List.find_opt
                              (function
                                | Tool_patch.Update { path = hunk_path; move_path; _ } ->
                                    absolute_path ~cwd
                                      (Option.value move_path
                                         ~default:hunk_path)
                                    = path
                                | _ -> false)
                              hunks
                          in
                          (match hunk with
                           | Some
                               (Tool_patch.Update
                                  { path = hunk_path; chunks; _ })
                             when List.for_all
                                    (fun (chunk : Tool_patch.chunk) ->
                                      chunk.old_lines <> []
                                      && chunk.new_lines <> [])
                                    chunks ->
                               let swapped =
                                 List.map
                                   (fun (chunk : Tool_patch.chunk) ->
                                     {
                                       chunk with
                                       Tool_patch.old_lines = chunk.new_lines;
                                       new_lines = chunk.old_lines;
                                     })
                                   chunks
                               in
                               (match
                                  Tool_patch.derive hunk_path swapped
                                    new_text
                                with
                                | Error _ -> None
                                | Ok (rebuilt, _) -> (
                                    let structured =
                                      Tool_edit.file_diff path rebuilt
                                        new_text
                                    in
                                    match parse_patch structured.patch with
                                    | Some ranges
                                      when patch_ranges ranges
                                           = patch_ranges recorded ->
                                        Some
                                          {
                                            path;
                                            old_text = Some rebuilt;
                                            new_text;
                                          }
                                    | _ -> None))
                           | _ -> None)))
          files
      in
      if diffs = [] then update
      else
        let existing =
          match Json.find "content" update with
          | Some (Json.Array items) -> items
          | _ -> []
        in
        (match update with
         | Json.Object fields ->
             Json.Object
               (List.map
                  (fun (key, value) ->
                    if key = "content" then
                      ( key,
                        Json.Array
                          (existing @ List.map diff_json diffs) )
                    else (key, value))
                  fields
               @
               if List.mem_assoc "content" fields then []
               else
                 [
                   ( "content",
                     Json.Array (List.map diff_json diffs) );
                 ])
         | other -> other)
  | _ -> update


type child_event =
  | Child_update of Json.t
  | Child_status of {
      status : string;
      error : (string * string) option;
    }

(* child.ts update: the opencode/session/child_update params. *)
let child_update_params ~root_session_id child event =
  obj
    ([
       ("rootSessionId", str root_session_id);
       ("childSessionId", str child.child_id);
       ("parentSessionId", str child.parent_id);
       ("depth", int child.depth);
     ]
    |> opt_field "title" (Option.map str child.child_title)
    |> fun fields ->
    fields
    @
    match event with
    | Child_update update ->
        [ ("type", str "update"); ("update", update) ]
    | Child_status { status; error } ->
        [ ("type", str "status"); ("status", str status) ]
        @
        match error with
        | Some (type_, message) ->
            [
              ( "error",
                obj [ ("type", str type_); ("message", str message) ] );
            ]
        | None -> [])

let child_update_notification ~root_session_id child event =
  obj
    [
      ("jsonrpc", str "2.0");
      ("method", str child_update_method);
      ("params", child_update_params ~root_session_id child event);
    ]

(* --- replay (acp/replay.ts updates) --- *)

(* History updates for one stored message: user text, assistant
   text/reasoning (ordinals count reasoning parts only) and tool
   call + terminal update, completed enriched with diffs. *)
(* content.ts partsToContentChunks for a replayed user file:
   file:// resource_link, data: image, data: text/json resource
   text, other data: resource blob; anything else drops. *)
let replay_file_chunk ~message_id file =
  let get name =
    match file with
    | Message.Object fields -> (
        match List.assoc_opt name fields with
        | Some (Message.String value) -> Some value
        | _ -> None)
    | _ -> None
  in
  let source_uri =
    match file with
    | Message.Object fields -> (
        match List.assoc_opt "source" fields with
        | Some (Message.Object source)
          when List.assoc_opt "type" source
               = Some (Message.String "uri") -> (
            match List.assoc_opt "uri" source with
            | Some (Message.String uri) -> Some uri
            | _ -> None)
        | _ -> None)
    | _ -> None
  in
  let mime = Option.value (get "mime") ~default:"application/octet-stream" in
  let filename = get "name" in
  let url =
    match source_uri with
    | Some uri -> uri
    | None ->
        "data:" ^ mime ^ ";base64," ^ Option.value (get "data") ~default:""
  in
  let chunk content =
    obj
      [
        ("sessionUpdate", str "user_message_chunk");
        ("messageId", str message_id);
        ("content", content);
      ]
  in
  let file_uri name =
    (* pathToFileURL of a bare filename, cwd-relative. *)
    let absolute =
      if Filename.is_relative name then Filename.concat (Sys.getcwd ()) name
      else name
    in
    "file://" ^ absolute
  in
  if String.length url >= 7 && String.sub url 0 7 = "file://" then
    Some
      (chunk
         (obj
            [
              ("type", str "resource_link");
              ("uri", str url);
              ("name", str (Option.value filename ~default:"file"));
              ("mimeType", str mime);
            ]))
  else if String.length url >= 5 && String.sub url 0 5 = "data:" then
    match String.index_opt url ',' with
    | None -> None
    | Some comma ->
        let header = String.sub url 5 (comma - 5) in
        let data =
          String.sub url (comma + 1) (String.length url - comma - 1)
        in
        let data_mime =
          match String.split_on_char ';' header with
          | first :: _ -> first
          | [] -> mime
        in
        if
          String.length data_mime >= 6
          && String.sub data_mime 0 6 = "image/"
        then
          Some
            (chunk
               (obj
                  [
                    ("type", str "image");
                    ("mimeType", str data_mime);
                    ("data", str data);
                    ( "uri",
                      str
                        (file_uri
                           (Option.value filename ~default:"image")) );
                  ]))
        else
          let resource =
            if
              (String.length data_mime >= 5
              && String.sub data_mime 0 5 = "text/")
              || data_mime = "application/json"
            then
              obj
                [
                  ( "uri",
                    str
                      (file_uri (Option.value filename ~default:"file")) );
                  ("mimeType", str data_mime);
                  ( "text",
                    str
                      (Option.value (Catalog_fetch.base64_decode data)
                         ~default:"") );
                ]
            else
              obj
                [
                  ( "uri",
                    str
                      (file_uri (Option.value filename ~default:"file")) );
                  ("mimeType", str data_mime);
                  ("blob", str data);
                ]
          in
          Some (chunk (obj [ ("type", str "resource"); ("resource", resource) ]))
  else None

(* compaction.ts replay/update: running compactions replay as
   nothing; completed/failed as the standard compaction_update when
   the client advertised it, else the session_info_update marker. *)
let replay_compaction ~standard ~message_id ~reason status =
  let marker status_name error =
    session_info_update
      ~meta:
        (obj
           [
             ( "opencode/compaction",
               obj
                 ([
                    ("status", str status_name);
                    ("messageId", str message_id);
                    ("reason", str reason);
                  ]
                 @
                 match error with
                 | Some (error : Message.error) ->
                     [
                       ( "error",
                         obj
                           [
                             ("type", str error.type_);
                             ("message", str error.message);
                           ] );
                     ]
                 | None -> []) );
           ])
      ()
  in
  match status with
  | Message.Compaction_running _ -> []
  | Message.Compaction_completed { summary; _ } ->
      if not standard then [ marker "completed" None ]
      else
        [
          obj
            [
              ("sessionUpdate", str "compaction_update");
              ("compactionId", str message_id);
              ("status", str "completed");
              ( "summary",
                if summary = "" then Json.Null
                else arr [ text_content summary ] );
            ];
        ]
  | Message.Compaction_failed { error; _ } ->
      if not standard then [ marker "failed" (Some error) ]
      else if error.type_ = "aborted" || error.type_ = "compaction.interrupted"
      then
        [
          obj
            [
              ("sessionUpdate", str "compaction_update");
              ("compactionId", str message_id);
              ("status", str "cancelled");
              ("summary", Json.Null);
            ];
        ]
      else
        let display =
          if
            error.message = ""
            || (error.type_ = "compaction.failed"
               && String.contains error.message '\n')
          then "Compaction failed"
          else error.message
        in
        [
          obj
            [
              ("sessionUpdate", str "compaction_update");
              ("compactionId", str message_id);
              ("status", str "failed");
              ("summary", Json.Null);
              ("error", str display);
            ];
        ]

let replay_updates ?(compaction = false) ~cwd (message : Message.t) :
    Json.t list =
  match message with
  | Message.User { base; text; files; _ } ->
      user_message_chunk ~message_id:base.id text
      :: List.filter_map (replay_file_chunk ~message_id:base.id)
           (Option.value files ~default:[])
  | Message.Compaction { base; reason; status } ->
      replay_compaction ~standard:compaction ~message_id:base.id ~reason
        status
  | Message.Assistant { base; content; _ } ->
      let reasoning_total =
        List.fold_left
          (fun acc part ->
            match part with Message.Reasoning _ -> acc + 1 | _ -> acc)
          0 content
      in
      ignore reasoning_total;
      let ordinal = ref (-1) in
      List.concat_map
        (fun part ->
          match part with
          | Message.Text { text; _ } ->
              [ agent_message_chunk ~message_id:base.id text ]
          | Message.Reasoning { text; _ } ->
              incr ordinal;
              [
                agent_thought_chunk ~message_id:base.id ~ordinal:!ordinal
                  text;
              ]
          | Message.Compaction_part _ -> []
          | Message.Tool { id; name; state; _ } ->
              let input_fields, metadata =
                match state with
                | Message.Streaming _ -> ([], None)
                | Message.Running { input; metadata; _ } ->
                    (input, Some metadata)
                | Message.Completed { input; metadata; _ } ->
                    (input, metadata)
                | Message.Error { input; metadata; _ } -> (input, metadata)
              in
              let input = Message.Object input_fields in
              let call =
                pending_tool_call ~cwd ~tool_call_id:id ~tool_name:name
                  ~input:(Some input)
              in
              (match state with
              | Message.Streaming _ -> [ call ]
              | Message.Running _ ->
                  [
                    call;
                    running_tool_update ~cwd ~tool_call_id:id
                      ~tool_name:name ~input:(Some input);
                  ]
              | Message.Completed { content; _ } ->
                  [
                    call;
                    with_completed_diffs ~cwd
                      { tool_name = name; input = Some input; metadata }
                      (completed_tool_update ~cwd ~tool_call_id:id
                         ~tool_name:name ~input:(Some input) ~metadata ~content);
                  ]
              | Message.Error { error; content; _ } ->
                  [
                    call;
                    error_tool_update ~cwd ~tool_call_id:id ~tool_name:name
                      ~input:(Some input) ~metadata
                      ~content:(Option.value content ~default:[])
                      ~error:error.Message.message;
                  ]))
        content
  | _ -> []

(* replay.ts history: message.list pages of 200 ascending, each
   page's updates emitted before the next page is fetched. *)
let replay_page_size = 200

let replay_pages ?compaction ~cwd session =
  let history = Session.history session in
  let rec pages acc = function
    | [] -> List.rev acc
    | messages ->
        let rec take n acc = function
          | [] -> (List.rev acc, [])
          | rest when n = 0 -> (List.rev acc, rest)
          | message :: rest -> take (n - 1) (message :: acc) rest
        in
        let page, rest = take replay_page_size [] messages in
        pages
          (List.concat_map (replay_updates ?compaction ~cwd) page :: acc)
          rest
  in
  pages [] history

let replay_history ?compaction ~cwd session =
  List.concat (replay_pages ?compaction ~cwd session)

(* Live child emit (turn.ts ChildUpdate): with child-session-updates
   the ext notification rides the current dispatch's notification
   stream in order; without it a projected update falls back to a
   standard session/update on the root session and status events
   drop (translate.ts route/childStatus). *)
(* One notification to the client: into the in-flight dispatch
   buffer when there is one, otherwise straight to the wire via
   the background writer (turn.ts background consumer). *)
let emit_notification server notification =
  let dispatch =
    with_state server (fun () ->
        Hashtbl.find_opt server.dispatches (Thread.id (Thread.self ())))
  in
  match dispatch with
  | Some (emit, _) -> emit notification
  | None -> (
      match server.background_write with
      | Some write -> write notification
      | None -> (
          Mutex.lock server.emit_mutex;
          (match server.current_emit with
           | Some emit -> emit notification
           | None -> ());
          Mutex.unlock server.emit_mutex))

let emit_child_live server ~root_session_id child event =
  if server.capabilities.child_session_updates then
    emit_notification server
      (child_update_notification ~root_session_id child
         (match event with
          | Child_update update -> Child_update (child_project child update)
          | Child_status _ as status -> status))
  else
    match event with
    | Child_update update ->
        emit_notification server
          (update_notification ~session_id:root_session_id
             (child_project child update))
    | Child_status _ -> ()

(* A woken root turn (background-result notice) streams as plain
   session/update notifications on the root session. *)
let emit_session_update server ~session_id update =
  emit_notification server (update_notification ~session_id update)

(* sessions.ts session.renamed subscription: only attached
   sessions get the title push *)
let emit_title_update server ~session_id ~title =
  let attached =
    with_state server (fun () -> Hashtbl.mem server.attached session_id)
  in
  if attached then
    emit_session_update server ~session_id
      (session_info_update ~title ())

let permission_reply_of_response response =
  match field "outcome" response with
  | Some outcome
    when string_field "outcome" outcome = Some "selected" -> (
      match string_field "optionId" outcome with
      | Some "once" -> Permission.Once
      | Some "always" -> Permission.Always
      | _ -> Permission.Reject)
  | _ -> Permission.Reject

let request_permission server ?child ~cwd request =
  match server.request_client with
  | None -> Error (internal_error "no ACP client channel")
  | Some request_client -> (
      match
        request_client "session/request_permission"
          (permission_params ?child ~cwd request)
      with
      | Ok response -> Ok (permission_reply_of_response response)
      | Error _ as error -> error)

let attach server session cwd additional_directories =
  let attached =
    {
      session;
      cwd;
      additional_directories;
      prompted = false;
      cancelled = false;
    }
  in
  with_state server (fun () ->
      Hashtbl.replace server.attached session.Session.id attached);
  attached

let require_attached server session_id =
  match
    with_state server (fun () -> Hashtbl.find_opt server.attached session_id)
  with
  | Some attached -> Ok attached
  | None -> Error (session_not_found session_id)


(* config-option.ts configOptions: model select (sorted by
   provider then name), effort select when the current model has
   variants, mode select. Falls back to the injected seam when
   no catalog is wired. *)
let config_options_of server attached catalog =
  if
    server.catalog_for = None && catalog.models = [] && catalog.modes = []
  then server.config_options attached
  else
    let session = attached.session in
    let current =
      match session.Session.model with
      | Some model -> Some (model.Message.providerID, model.Message.id)
      | None -> catalog.default_model
    in
    let advertised (provider, model) = provider ^ "/" ^ model in
    let current_model =
      Option.bind current (fun (provider, model) ->
          List.find_opt
            (fun (item : catalog_model) ->
              item.provider_id = provider && item.model_id = model)
            catalog.models)
    in
    let variants =
      match current_model with Some item -> item.variants | None -> []
    in
    let current_variant =
      match session.Session.model with
      | Some model -> model.Message.variant
      | None -> None
    in
    let select_variant =
      match current_variant with
      | Some variant when List.mem variant variants -> variant
      | _ ->
          if List.mem "default" variants || variants = [] then "default"
          else List.hd variants
    in
    let title_case variant =
      String.split_on_char '_' variant
      |> List.concat_map (String.split_on_char '-')
      |> List.map (fun part ->
             if part = "" then part
             else
               String.make 1 (Char.uppercase_ascii part.[0])
               ^ String.sub part 1 (String.length part - 1))
      |> String.concat " "
    in
    let sorted =
      List.sort
        (fun (a : catalog_model) (b : catalog_model) ->
          match String.compare a.provider_id b.provider_id with
          | 0 -> String.compare a.model_name b.model_name
          | order -> order)
        catalog.models
    in
    let model_option =
      obj
        [
          ("id", str "model");
          ("name", str "Model");
          ("category", str "model");
          ("type", str "select");
          ( "currentValue",
            str
              (match current with
              | Some ref -> advertised ref
              | None -> "") );
          ( "options",
            arr
              (List.map
                 (fun (item : catalog_model) ->
                   obj
                     [
                       ( "value",
                         str (item.provider_id ^ "/" ^ item.model_id) );
                       ( "name",
                         str (item.provider_name ^ " / " ^ item.model_name)
                       );
                     ])
                 sorted) );
        ]
    in
    let effort_option =
      if variants = [] then []
      else
        [
          obj
            [
              ("id", str "effort");
              ("name", str "Effort");
              ( "description",
                str "Available effort levels for this model" );
              ("category", str "thought_level");
              ("type", str "select");
              ("currentValue", str select_variant);
              ( "options",
                arr
                  (List.map
                     (fun variant ->
                       obj
                         [
                           ("value", str variant);
                           ("name", str (title_case variant));
                         ])
                     (variants
                     @ if List.mem "default" variants then []
                       else [ "default" ])) );
            ];
        ]
    in
    let mode_option =
      obj
        [
          ("id", str "mode");
          ("name", str "Session Mode");
          ("category", str "mode");
          ("type", str "select");
          ( "currentValue",
            str
              (match session.Session.agent with
              | Some agent -> agent
              | None -> Option.value catalog.default_mode ~default:"build")
          );
          ( "options",
            arr
              (List.map
                 (fun (mode : catalog_mode) ->
                   obj
                     ([
                        ("value", str mode.mode_id);
                        ("name", str mode.mode_name);
                      ]
                     |> opt_field "description"
                          (match mode.mode_description with
                           | Some "" | None -> None
                           | Some text -> Some (str text))))
                 catalog.modes) );
        ]
    in
    [ model_option ] @ effort_option @ [ mode_option ]

let invalid_model ~provider_id ~model_id =
  invalid_params
    ~data:
      (obj
         [ ("providerId", str provider_id); ("modelId", str model_id) ])
    ("model not found: " ^ model_id)

let invalid_effort effort =
  invalid_params
    ~data:(obj [ ("effort", str effort) ])
    ("effort not found: " ^ effort)

let invalid_mode mode =
  invalid_params
    ~data:(obj [ ("mode", str mode) ])
    ("mode not found: " ^ mode)


(* sessions.ts attach: after new/load/resume/fork the client gets
   available_commands_update only; config_option_update is sent
   when catalog/selection actually changes. *)
let queue_attach_updates server attached catalog =
  begin
    let session_id = attached.session.Session.id in
    let commands =
      catalog.commands
      @ [ ("compact", "Compact the session") ]
      @ catalog.skills
    in
    let notification =
          update_notification ~session_id
            (obj
               [
                 ("sessionUpdate", str "available_commands_update");
                 ( "availableCommands",
                   arr
                     (List.map
                        (fun (name, description) ->
                          obj
                            [
                              ("name", str name);
                              ("description", str description);
                            ])
                        commands) );
               ])
    in
    match
      with_state server (fun () ->
          Hashtbl.find_opt server.dispatches (Thread.id (Thread.self ())))
    with
    | Some (_, after) -> after := !after @ [ notification ]
    | None -> server.after_response <- server.after_response @ [ notification ]
  end

let additional_of params =
  Option.value (array_field "additionalDirectories" params) ~default:[]
  |> List.filter_map Json.as_string

(* service.ts newSession order: directories, mcpServers, catalog
   load for params.cwd (a catalog failure leaves no session),
   then create + attach. *)
let new_session server params =
  let cwd = Option.value (string_field "cwd" params) ~default:"" in
  match parse_directories ~cwd (additional_of params) with
  | Error e -> Error e
  | Ok additional -> (
      match supported_mcp_servers params with
      | Error e -> Error e
      | Ok _ -> (
          match get_catalog server cwd with
          | Error e -> Error e
          | Ok catalog ->
              let location =
                { Session.directory = cwd; workspaceID = None }
              in
              let session =
                match Session_store.create server.store ~location () with
                | Ok session -> session
                | Error _ -> Session.create_new ~location ()
              in
              let attached = attach server session cwd additional in
              server.persist attached.session;
              queue_attach_updates server attached catalog;
              Ok
                (obj
                   [
                     ("sessionId", str attached.session.Session.id);
                     ( "configOptions",
                       arr (config_options_of server attached catalog) );
                   ])))

(* service.ts load/resume/fork order: directories, mcpServers,
   then getSession (decodeSessionID + lookup + directory check),
   then attach, whose catalog loads for the session's own
   location directory -- not params.cwd. Fork attaches the forked
   session, so it passes [~attach_catalog:false] and checks the
   catalog after the fork exists, as the original does. *)
let get_existing server params ~attach_catalog =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  let cwd = Option.value (string_field "cwd" params) ~default:"" in
  match parse_directories ~cwd (additional_of params) with
  | Error e -> Error e
  | Ok additional -> (
      match supported_mcp_servers params with
      | Error e -> Error e
      | Ok _ ->
          (* ACPClient.decodeSessionID: a non-"ses" id is an
             invalid request on the sessionID field. *)
          if
            String.length session_id < 3
            || String.sub session_id 0 3 <> "ses"
          then
            Error (invalid_request ~field:"sessionID" "Invalid session ID")
          else
            match Session_store.get server.store session_id with
            | None -> Error (session_not_found session_id)
            | Some session ->
                let known_cwd =
                  match
                    with_state server (fun () ->
                        Hashtbl.find_opt server.attached session_id)
                  with
                  | Some attached -> attached.cwd
                  | None -> session.Session.location.directory
                in
                if resolve_directory known_cwd <> resolve_directory cwd
                then
                  Error
                    (session_directory_mismatch ~session_id ~cwd
                       ~directory:session.Session.location.directory)
                else if not attach_catalog then Ok (session, additional, None)
                else
                  match
                    get_catalog server session.Session.location.directory
                  with
                  | Error e -> Error e
                  | Ok catalog -> Ok (session, additional, Some catalog))

(* session/load replays history as session/update notifications
   before the response (replay.ts history); resume does not. *)
let load_session server ~emit params =
  match get_existing server params ~attach_catalog:true with
  | Error e -> Error e
  | Ok (session, additional, Some catalog) ->
      let attached =
        attach server session session.Session.location.directory additional
      in
      List.iter
        (List.iter emit)
        (replay_pages ~compaction:server.capabilities.compaction
           ~cwd:attached.cwd attached.session);
      queue_attach_updates server attached catalog;
      Ok
        (obj
           [ ("configOptions", arr (config_options_of server attached catalog)) ])
  | Ok (_, _, None) -> Error (from_unknown ())

let resume_session server params =
  match get_existing server params ~attach_catalog:true with
  | Error e -> Error e
  | Ok (session, additional, Some catalog) ->
      let attached =
        attach server session session.Session.location.directory additional
      in
      queue_attach_updates server attached catalog;
      Ok
        (obj
           [ ("configOptions", arr (config_options_of server attached catalog)) ])
  | Ok (_, _, None) -> Error (from_unknown ())

(* session/fork: a new root session carrying a copy of the source
   history (fresh message ids, fork boundary recorded), inheriting
   project/location/agent/model. An empty child session made the
   model answer the follow-up with no context at all. *)
let fork_session server params =
  match get_existing server params ~attach_catalog:false with
  | Error e -> Error e
  | Ok (parent, additional, _) -> (
      match
        Session_store.create server.store ?agent:parent.Session.agent
          ?model:parent.Session.model
          ?title:(Session_deep.fork_title parent.Session.title)
          ~projectID:parent.Session.projectID
          ~location:parent.Session.location ?subpath:parent.Session.subpath
          ?metadata:parent.Session.metadata
          ?permissions:parent.Session.permissions ()
      with
      | Error _ -> Error (from_unknown ())
      | Ok forked ->
          let history =
            Session.history parent |> List.filter Session_deep.is_settled
          in
          let event_id = Message.create_id () in
          List.iteri
            (fun seq message ->
              ignore
                (Session.add_message forked
                   (Session_deep.copy_message
                      (Printf.sprintf "%s_%d" event_id seq)
                      message)))
            history;
          (match List.rev history with
           | last :: _ ->
               forked.Session.fork <-
                 Some
                   {
                     Session.sessionID = parent.Session.id;
                     boundary_type = "through";
                     boundary_messageID = Message.id last;
                   }
           | [] -> ());
          Session.touch forked;
          server.persist forked;
          (match (server.db, List.rev history) with
          | Some db, last :: _ ->
              let copied_seq =
                match
                  Sqlite_store.message_seq db parent.Session.id
                    (Message.id last)
                with
                | Some seq -> seq
                | None -> List.length history - 1
              in
              Session_deep.repl_fork db ~source_id:parent.Session.id
                ~target_id:forked.Session.id
                ~through_seq:(Some copied_seq)
          | _ -> ());
          (* attach loads the catalog for the forked session's
             location; a failure leaves the fork in the store,
             as in the original. *)
          match get_catalog server forked.Session.location.directory with
          | Error e -> Error e
          | Ok catalog ->
              let attached =
                attach server forked forked.Session.location.directory
                  additional
              in
              queue_attach_updates server attached catalog;
              Ok
                (obj
                   [
                     ("sessionId", str forked.Session.id);
                     ( "configOptions",
                       arr (config_options_of server attached catalog) );
                   ]))

let iso_of_ms ms =
  let seconds = Int64.to_float ms /. 1000.0 in
  let tm = Unix.gmtime seconds in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec
    (Int64.to_int (Int64.rem ms 1000L))

let list_sessions server params =
  let cwd_filter = string_field "cwd" params in
  let cwd_ok =
    match cwd_filter with
    | Some cwd -> (
        match parse_cwd cwd with Error e -> Error e | Ok _ -> Ok ())
    | None -> Ok ()
  in
  match cwd_ok with
  | Error e -> Error e
  | Ok () ->
      let sessions =
        Session_store.list server.store ~order:Session_store.Desc
          ~limit:100 ()
        |> List.filter (fun session ->
               match cwd_filter with
               | None -> true
               | Some cwd -> session.Session.location.directory = cwd)
        |> List.map (fun session ->
               let attached =
                 with_state server (fun () ->
                     Hashtbl.find_opt server.attached session.Session.id)
               in
               let cwd =
                 match attached with
                 | Some a -> a.cwd
                 | None -> session.Session.location.directory
               in
               let additional =
                 match attached with
                 | Some a -> a.additional_directories
                 | None -> []
               in
               obj
                 ([
                    ("sessionId", str session.Session.id);
                    ("cwd", str cwd);
                  ]
                 |> opt_field "additionalDirectories"
                      (if additional = [] then None
                       else Some (arr (List.map str additional)))
                 |> fun fields ->
                 fields
                 @ [
                     ( "title",
                       str
                         (match session.Session.title with
                          | Some title when title <> "" -> title
                          | _ ->
                              (* session-title-fallback.ts *)
                              (if session.Session.parentID <> None then
                                 "Child session - "
                               else "New session - ")
                              ^ iso_of_ms session.Session.time_created) );
                     ("updatedAt", str (iso_of_ms session.Session.time_updated));
                   ]
                 |> opt_field "_meta"
                      (match session.Session.parentID with
                       | None -> None
                       | Some parent_id ->
                           Some
                             (obj
                                [
                                  ( child_meta_key,
                                    obj
                                      ([
                                         ("id", str session.Session.id);
                                         ("parentID", str parent_id);
                                       ]
                                      |> opt_field "title"
                                           (Option.map str
                                              session.Session.title)) );
                                ]))))
      in
      Ok (obj [ ("sessions", arr sessions) ])

let delete_session server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  ignore (Session_store.remove server.store session_id);
  with_state server (fun () -> Hashtbl.remove server.attached session_id);
  Ok (obj [])

let close_session server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  (match
     with_state server (fun () -> Hashtbl.find_opt server.attached session_id)
   with
  | Some attached ->
      attached.cancelled <- true;
      (match server.cancel_handler with
       | Some handler -> handler session_id
       | None -> ());
      (* service.ts discardUnprompted: closing a never-prompted empty
         session removes it instead of keeping it. *)
      if (not attached.prompted) && Session.count attached.session = 0 then
        ignore (Session_store.remove server.store session_id)
  | None -> ());
  with_state server (fun () -> Hashtbl.remove server.attached session_id);
  Ok (obj [])

let set_mode server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match require_attached server session_id with
  | Error e -> Error e
  | Ok attached -> (
      match string_field "modeId" params with
      | None -> Error (invalid_request ~field:"modeId" "modeId is required")
      | Some mode -> (
          (* service.ts setSessionMode: select against the
             attached location's catalog, reloading once on an
             invalid mode (withReload). *)
          let attempt catalog =
            if
              catalog.modes <> []
              && not
                   (List.exists
                      (fun (item : catalog_mode) -> item.mode_id = mode)
                      catalog.modes)
            then Error (invalid_mode mode)
            else begin
              attached.session.Session.agent <- Some mode;
              server.persist attached.session;
              Ok (obj [])
            end
          in
          match get_catalog server attached.cwd with
          | Error e -> Error e
          | Ok catalog -> (
              match attempt catalog with
              | Ok _ as ok -> ok
              | Error _ -> (
                  match reload_catalog server attached.cwd with
                  | Error e -> Error e
                  | Ok catalog -> attempt catalog))))

let set_config_option server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match require_attached server session_id with
  | Error e -> Error e
  | Ok attached -> (
      let config_id =
        Option.value (string_field "configId" params) ~default:""
      in
      match field "value" params with
      | Some (Json.String value) -> (
          (* config-option.ts resolveChange against the attached
             location's catalog; service.ts withReload retries
             once after a catalog reload on invalid model, mode
             or effort (not on an unknown config option). *)
          let session = attached.session in
          let attempt catalog =
            if
              server.catalog_for = None && catalog.models = []
              && catalog.modes = []
            then Ok ()
            else
              match config_id with
            | "model" -> (
                (* config-option.ts parseModelSelection: exact
                   provider/model, else provider/model/variant by
                   last separator when that variant exists *)
                let find provider_id model_id =
                  List.find_opt
                    (fun (item : catalog_model) ->
                      item.provider_id = provider_id
                      && item.model_id = model_id)
                    catalog.models
                in
                let split_first value =
                  match String.index_opt value '/' with
                  | Some index ->
                      ( String.sub value 0 index,
                        String.sub value (index + 1)
                          (String.length value - index - 1) )
                  | None -> (value, "")
                in
                let provider_id, model_id = split_first value in
                let exact = find provider_id model_id in
                let base, variant =
                  match exact with
                  | Some item -> (Some item, None)
                  | None -> (
                      match String.rindex_opt value '/' with
                      | Some index ->
                          let base_value = String.sub value 0 index in
                          let variant =
                            String.sub value (index + 1)
                              (String.length value - index - 1)
                          in
                          let bp, bm = split_first base_value in
                          (match find bp bm with
                           | Some item when List.mem variant item.variants ->
                               (Some item, Some variant)
                           | _ -> (None, None))
                      | None -> (None, None))
                in
                match base with
                | None ->
                    Error (true, invalid_model ~provider_id ~model_id:value)
                | Some item ->
                    let variant =
                      match variant with
                      | Some _ -> variant
                      | None -> (
                          match session.Session.model with
                          | Some model
                            when model.Message.providerID = item.provider_id
                                 && model.Message.id = item.model_id
                                 && (model.Message.variant = Some "default"
                                     || (match model.Message.variant with
                                         | Some v ->
                                             List.mem v item.variants
                                         | None -> false)) ->
                              model.Message.variant
                          | _ -> None)
                    in
                    session.Session.model <-
                      Some
                        {
                          Message.id = item.model_id;
                          providerID = item.provider_id;
                          variant;
                        };
                    Ok ())
            | "effort" -> (
                let current =
                  match session.Session.model with
                  | Some model ->
                      Some (model.Message.providerID, model.Message.id)
                  | None -> catalog.default_model
                in
                let item =
                  Option.bind current (fun (provider, model) ->
                      List.find_opt
                        (fun (entry : catalog_model) ->
                          entry.provider_id = provider
                          && entry.model_id = model)
                        catalog.models)
                in
                match (current, item) with
                | Some (provider, model), Some entry
                  when value = "default"
                       || List.mem value entry.variants ->
                    session.Session.model <-
                      Some
                        {
                          Message.id = model;
                          providerID = provider;
                          variant = Some value;
                        };
                    Ok ()
                | _ -> Error (true, invalid_effort value))
            | "mode" ->
                if
                  List.exists
                    (fun (item : catalog_mode) -> item.mode_id = value)
                    catalog.modes
                then begin
                  session.Session.agent <- Some value;
                  Ok ()
                end
                else Error (true, invalid_mode value)
            | _ -> Error (false, unknown_config_option config_id)
          in
          let reply catalog =
            server.persist attached.session;
            Ok
              (obj
                 [
                   ( "configOptions",
                     arr (config_options_of server attached catalog) );
                 ])
          in
          match get_catalog server attached.cwd with
          | Error e -> Error e
          | Ok catalog -> (
              match attempt catalog with
              | Ok () -> reply catalog
              | Error (false, e) -> Error e
              | Error (true, _) -> (
                  match reload_catalog server attached.cwd with
                  | Error e -> Error e
                  | Ok catalog -> (
                      match attempt catalog with
                      | Ok () -> reply catalog
                      | Error (_, e) -> Error e))))
      | _ -> Error (unknown_config_option config_id))

let prompt server ~emit params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match require_attached server session_id with
  | Error e -> Error e
  | Ok attached -> (
      let blocks = Option.value (array_field "prompt" params) ~default:[] in
      (* turn.ts prompt: synchronous FiberMap claim, a second
         concurrent prompt for the session fails; then the
         location catalog loads before the prompt is prepared,
         so a NotReady catalog fails the prompt. The host turn
         admits the prepared prompt (files/synthetic/slash/skill)
         itself; adding bare text here discarded everything but
         the visible text. *)
      let claimed =
        with_state server (fun () ->
            if Hashtbl.mem server.active_prompts session_id then false
            else begin
              Hashtbl.replace server.active_prompts session_id ();
              true
            end)
      in
      if not claimed then
        Error
          (service_failure ~service:"session"
             ("Session already has an active ACP prompt: " ^ session_id))
      else begin
        attached.prompted <- true;
        attached.cancelled <- false;
        let result =
          Fun.protect
            ~finally:(fun () ->
              with_state server (fun () ->
                  Hashtbl.remove server.active_prompts session_id))
            (fun () ->
              match get_catalog server attached.cwd with
              | Error e -> Error e
              | Ok _ -> (
                  match prepare_prompt blocks with
                  | Error e -> Error e
                  | Ok prepared ->
                      server.turn ~session_id ~prompt:prepared ~emit))
        in
        server.persist attached.session;
        match result with
        | Ok response when attached.cancelled ->
            (* settle: interrupted terminal, whatever the turn
               folded before the interrupt landed. *)
            Ok
              (obj
                 (List.map
                    (fun (name, value) ->
                      if name = "stopReason" then (name, str "cancelled")
                      else (name, value))
                    (match response with
                     | Json.Object fields -> fields
                     | _ -> [])))
        | result -> result
      end)

let cancel server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  (match
     with_state server (fun () -> Hashtbl.find_opt server.attached session_id)
   with
  | Some attached -> attached.cancelled <- true
  | None -> ());
  (match server.cancel_handler with
   | Some handler -> handler session_id
   | None -> ());
  ()

let steer server params =
  (* agent.ts parseSteering: sessionId string + prompt array *)
  match (string_field "sessionId" params, array_field "prompt" params) with
  | None, _ | _, None ->
      Error
        (invalid_params
           ~data:(obj [ ("details", str "sessionId and prompt are required") ])
           "Invalid steering request")
  | Some session_id, Some blocks -> (
      match prepare_prompt blocks with
      | Error e -> Error e
      | Ok prepared -> (
          match server.steer_handler with
          | Some handler when handler session_id prepared ->
              Ok (obj [ ("outcome", str "injected") ])
          | _ ->
              Ok
                (obj
                   [
                     ("outcome", str "promptRequired");
                     ("reason", str "noRunningTurn");
                   ])))

(* --- JSON-RPC framing --- *)

let result_response id result =
  obj [ ("jsonrpc", str "2.0"); ("id", id); ("result", result) ]

let error_response id error =
  obj [ ("jsonrpc", str "2.0"); ("id", id); ("error", error_json error) ]

let method_not_found method_ =
  {
    code = -32601;
    message = "\"Method not found\": " ^ method_;
    data = obj [ ("method", str method_) ];
  }

(* Handle one decoded message. Returns response lines to write, in
   order: session/update notifications emitted during a prompt come
   before the prompt response, as in the original connection. *)
let handle server message =
  let id = field "id" message in
  let method_ = string_field "method" message in
  let params = Option.value (field "params" message) ~default:(obj []) in
  let notifications = ref [] in
  let after = ref [] in
  (* Live connection (serve_stdio installed the writer): updates
     stream to the wire as they happen, so a permission request
     never overtakes the tool_call update that precedes it and
     the client sees tokens during the turn, not after it.
     Without a writer (unit handle_line) they buffer in order. *)
  let sink notification =
    match server.background_write with
    | Some write -> write notification
    | None -> notifications := notification :: !notifications
  in
  let emit update =
    let session_id =
      Option.value (string_field "sessionId" params) ~default:""
    in
    sink (update_notification ~session_id update)
  in
  let thread_id = Thread.id (Thread.self ()) in
  with_state server (fun () ->
      Hashtbl.replace server.dispatches thread_id (sink, after));
  let dispatch () =
    match method_ with
    | Some "initialize" ->
        server.capabilities <-
          parse_capabilities (field "clientCapabilities" params);
        Ok (initialize_result ~version:server.version params)
    | Some "authenticate" -> authenticate params
    | Some "session/new" -> new_session server params
    | Some "session/load" -> load_session server ~emit params
    | Some "session/list" -> list_sessions server params
    | Some "session/delete" -> delete_session server params
    | Some "session/resume" -> resume_session server params
    | Some "session/close" -> close_session server params
    | Some "session/fork" -> fork_session server params
    | Some "session/set_config_option" -> set_config_option server params
    | Some "session/set_mode" -> set_mode server params
    | Some "session/prompt" -> prompt server ~emit params
    | Some "_session/steering" -> steer server params
    | Some other -> Error (method_not_found other)
    | None ->
        Error
          {
            code = -32600;
            message = "Invalid Request";
            data = obj [];
          }
  in
  Fun.protect
    ~finally:(fun () ->
      with_state server (fun () -> Hashtbl.remove server.dispatches thread_id))
    (fun () ->
      match (id, method_) with
      | None, Some "session/cancel" ->
          cancel server params;
          []
      | None, _ -> [] (* other notifications are ignored *)
      | Some id, _ ->
          let response =
            match dispatch () with
            | Ok result -> result_response id result
            | Error error -> error_response id error
          in
          let legacy_after = server.after_response in
          server.after_response <- [];
          List.rev !notifications @ [ response ] @ !after @ legacy_after)

let handle_line server line =
  let trimmed = String.trim line in
  if trimmed = "" then []
  else
    match Json.parse trimmed with
    | Error _ ->
        [
          error_response Json.Null
            { code = -32700; message = "Parse error"; data = Json.Null };
        ]
    | Ok message -> handle server message

(* ndJsonStream stdio loop: one JSON value per line each way.
   Raw fd IO: channel input_line blocks holding the channel lock,
   which would deadlock the elicitation reader against the main
   loop. Server->client requests (elicitation/create) write a
   request with a fresh id and read until its response;
   interleaved client messages queue for the main loop. *)
let serve_stdio server ?(input = stdin) ?(output = stdout) () =
  let in_fd = Unix.descr_of_in_channel input in
  let out_fd = Unix.descr_of_out_channel output in
  let buffer = Buffer.create 8192 in
  let read_line () =
    let rec find_newline () =
      let contents = Buffer.contents buffer in
      match String.index_opt contents '\n' with
      | Some index ->
          let line = String.sub contents 0 index in
          Buffer.clear buffer;
          Buffer.add_string buffer
            (String.sub contents (index + 1)
               (String.length contents - index - 1));
          Some line
      | None ->
          let chunk = Bytes.create 8192 in
          let count = Unix.read in_fd chunk 0 8192 in
          if count = 0 then
            if Buffer.length buffer = 0 then None
            else
              let line = Buffer.contents buffer in
              Buffer.clear buffer;
              Some line
          else begin
            Buffer.add_subbytes buffer chunk 0 count;
            find_newline ()
          end
    in
    find_newline ()
  in
  let write_mutex = Mutex.create () in
  let write message =
    let text = Json.to_string message ^ "\n" in
    Mutex.lock write_mutex;
    let rec go offset =
      if offset < String.length text then
        let written =
          Unix.write out_fd (Bytes.of_string text) offset
            (String.length text - offset)
        in
        go (offset + written)
    in
    go 0;
    Mutex.unlock write_mutex
  in
  (* Connection multiplex (connection.ts): one reader thread owns
     stdin. Responses route to the waiting server->client request
     (a background child's ask included); everything else queues
     for the dispatch loop, so background threads never race the
     main loop for input lines. *)
  let inbox_mutex = Mutex.create () in
  let inbox_ready = Condition.create () in
  (* Parse errors queue in input order too: writing them from the
     reader thread let a later malformed line overtake responses
     to earlier requests still being dispatched. *)
  let inbox : (Json.t, unit) result Queue.t = Queue.create () in
  let waiters : (int, (Json.t, rpc_error) result option ref) Hashtbl.t =
    Hashtbl.create 8
  in
  let closed = ref false in
  let reader () =
    let rec go () =
      match read_line () with
      | None ->
          Mutex.lock inbox_mutex;
          closed := true;
          Condition.broadcast inbox_ready;
          Mutex.unlock inbox_mutex
      | Some line -> (
          (match Json.parse (String.trim line) with
           | Ok message -> (
               Mutex.lock inbox_mutex;
               let routed =
                 match (field "id" message, string_field "method" message) with
                 | Some (Json.Number text), None -> (
                     match int_of_string_opt text with
                     | Some id -> (
                         match Hashtbl.find_opt waiters id with
                         | Some slot ->
                             slot :=
                               Some
                                 (match field "result" message with
                                  | Some result -> Ok result
                                  | None -> (
                                      match field "error" message with
                                      | Some error ->
                                          Error
                                            {
                                              code =
                                                Option.value
                                                  (Option.bind
                                                     (field "code" error)
                                                     Json.as_int)
                                                  ~default:(-32603);
                                              message =
                                                Option.value
                                                  (string_field "message"
                                                     error)
                                                  ~default:
                                                    "elicitation failed";
                                              data =
                                                Option.value
                                                  (field "data" error)
                                                  ~default:(obj []);
                                            }
                                      | None ->
                                          Error
                                            (internal_error
                                               "elicitation failed")));
                             true
                         | None -> false)
                     | None -> false)
                 | _ -> false
               in
               if not routed then Queue.add (Ok message) inbox;
               Condition.broadcast inbox_ready;
               Mutex.unlock inbox_mutex)
           | Error _ ->
               if String.trim line <> "" then begin
                 Mutex.lock inbox_mutex;
                 Queue.add (Error ()) inbox;
                 Condition.broadcast inbox_ready;
                 Mutex.unlock inbox_mutex
               end);
          go ())
    in
    go ()
  in
  let request method_ params =
    Mutex.lock inbox_mutex;
    let id = server.next_request_id in
    server.next_request_id <- id + 1;
    let slot = ref None in
    Hashtbl.replace waiters id slot;
    Mutex.unlock inbox_mutex;
    write
      (obj
         [
           ("jsonrpc", str "2.0");
           ("id", int id);
           ("method", str method_);
           ("params", params);
         ]);
    Mutex.lock inbox_mutex;
    while !slot = None && not !closed do
      Condition.wait inbox_ready inbox_mutex
    done;
    Hashtbl.remove waiters id;
    let result = !slot in
    Mutex.unlock inbox_mutex;
    match result with
    | Some result -> result
    | None -> Error (internal_error "ACP client closed the connection")
  in
  server.request_client <- Some request;
  server.background_write <- Some write;
  ignore (Thread.create reader ());
  (* Concurrent dispatch (agent.ts handlers run as independent
     fibers): a prompt turn no longer blocks session/cancel,
     _session/steering, or prompts on other sessions behind it.
     Writes stay serialized in [write]; per-dispatch emit/after
     state is thread-keyed in [handle]. *)
  let workers = ref [] in
  let rec loop () =
    Mutex.lock inbox_mutex;
    while Queue.is_empty inbox && not !closed do
      Condition.wait inbox_ready inbox_mutex
    done;
    let message =
      if Queue.is_empty inbox then None else Some (Queue.take inbox)
    in
    Mutex.unlock inbox_mutex;
    match message with
    | None -> ()
    | Some (Error ()) ->
        write
          (error_response Json.Null
             { code = -32700; message = "Parse error"; data = Json.Null });
        loop ()
    | Some (Ok message) ->
        let worker =
          Thread.create
            (fun () ->
              try List.iter write (handle server message)
              with _ -> ())
            ()
        in
        workers := worker :: !workers;
        loop ()
  in
  loop ();
  List.iter Thread.join !workers;
  server.background_write <- None;
  server.request_client <- None
