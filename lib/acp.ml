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

(* error.ts fromUnknown: never leak raw defect details. *)
let from_unknown () = service_failure "Internal service failure"

let error_json error =
  obj
    [
      ("code", int error.code);
      ("message", str error.message);
      ("data", error.data);
    ]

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
    | Some auth -> present (field "terminal" auth)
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
          let dedup =
            List.fold_left
              (fun acc d ->
                if d = cwd || List.mem d acc then acc else acc @ [ d ])
              [] additional
          in
          Ok dedup)

(* service.ts supportedMcpServers: stdio (no type) and http only. *)
let supported_mcp_servers params =
  let servers = Option.value (array_field "mcpServers" params) ~default:[] in
  let supported server =
    match string_field "type" server with
    | None -> true
    | Some "http" -> true
    | Some _ -> false
  in
  if List.for_all supported servers then Ok servers
  else
    Error
      (invalid_request ~field:"mcpServers"
         "Only stdio and HTTP MCP servers are supported")

(* --- prompt content (acp/prompt.ts, content.ts subset) --- *)

type prompt_content = {
  text : string;
  files : (string * string option) list; (* uri, name *)
  slash : (string * string) option; (* name, args *)
}

let detect_slash text =
  let trimmed = String.trim text in
  if String.length trimmed < 2 || trimmed.[0] <> '/' then None
  else
    let rest = String.sub trimmed 1 (String.length trimmed - 1) in
    let parts =
      String.split_on_char ' ' rest
      |> List.filter (fun p -> p <> "")
    in
    match parts with
    | [] -> None
    | name :: args -> Some (name, String.concat " " args)

let prepare_prompt blocks =
  let image_without_data =
    List.exists
      (fun block ->
        string_field "type" block = Some "image"
        && string_field "data" block = None
        && string_field "uri" block = None)
      blocks
  in
  if image_without_data then
    Error
      (invalid_request ~field:"prompt" "image content has no data or uri")
  else
    let texts =
      List.filter_map
        (fun block ->
          match string_field "type" block with
          | Some "text" -> string_field "text" block
          | _ -> None)
        blocks
    in
    let files =
      List.filter_map
        (fun block ->
          match string_field "type" block with
          | Some "resource_link" ->
              Option.map
                (fun uri -> (uri, string_field "name" block))
                (string_field "uri" block)
          | Some "resource" -> (
              match field "resource" block with
              | Some resource ->
                  Option.map
                    (fun uri -> (uri, string_field "name" resource))
                    (string_field "uri" resource)
              | None -> None)
          | Some "image" ->
              Option.map
                (fun uri -> (uri, None))
                (string_field "uri" block)
          | _ -> None)
        blocks
    in
    let text = String.concat "\n" texts in
    Ok { text; files; slash = detect_slash text }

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

type server = {
  version : string;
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
  mutable queued : Json.t list;
  mutable next_request_id : int;
}

let create_server ?(version = default_version) ?(config_options = fun _ -> [])
    ~turn () =
  {
    version;
    store = Session_store.create_store ();
    attached = Hashtbl.create 16;
    capabilities = no_capabilities;
    config_options;
    turn;
    request_client = None;
    queued = [];
    next_request_id = 1;
  }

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

let input_bool input name =
  match input with
  | Some (Message.Object fields) -> (
      match List.assoc_opt name fields with
      | Some (Message.Bool value) -> Some value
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

(* String.replace / replaceAll for the edit preview. *)
let replace_substring ~all text needle replacement =
  if needle = "" then None
  else
    let n = String.length text and m = String.length needle in
    let rec find from =
      if from + m > n then None
      else if String.sub text from m = needle then Some from
      else find (from + 1)
    in
    match find 0 with
    | None -> None
    | Some first ->
        if not all then
          Some
            (String.sub text 0 first ^ replacement
            ^ String.sub text (first + m) (n - first - m))
        else
          let buf = Buffer.create n in
          let rec go from =
            match find from with
            | None -> Buffer.add_substring buf text from (n - from)
            | Some at ->
                Buffer.add_substring buf text from (at - from);
                Buffer.add_string buf replacement;
                go (at + m)
          in
          go 0;
          Some (Buffer.contents buf)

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

let permission_previews ~cwd tool_name input =
  match canonical_name tool_name with
  | "patch" -> patch_previews ~cwd input
  | "edit" -> (
      match
        ( input_string input "path",
          input_string input "oldString",
          input_string input "newString" )
      with
      | Some path, Some old_string, Some new_string ->
          let absolute = absolute_path ~cwd path in
          (match read_file_opt absolute with
           | None -> []
           | Some old_text -> (
               match
                 replace_substring
                   ~all:(input_bool input "replaceAll" = Some true)
                   old_text old_string new_string
               with
               | None -> []
               | Some new_text ->
                   [ { path = absolute; old_text = Some old_text; new_text } ]))
      | _ -> [])
  | "write" -> (
      match (input_string input "path", input_string input "content") with
      | Some path, Some content ->
          let absolute = absolute_path ~cwd path in
          [
            {
              path = absolute;
              old_text = read_file_opt absolute;
              new_text = content;
            };
          ]
      | _ -> [])
  | _ -> []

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

let permission_params ~cwd (request : Permission.request) =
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
    match request.source with
    | Some source -> source.Permission.id
    | None -> request.id
  in
  let tool_name = Option.value request.tool_name ~default:request.action in
  let input = request.tool_input in
  let previews = permission_previews ~cwd tool_name input in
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
             | Some title -> [ ("title", str title) ]
             | None -> [])
          @ [
              ("kind", str (permission_kind tool_name));
              ("status", str "pending");
              ( "locations",
                arr (permission_locations ~cwd tool_name input request) );
            ]
          @ (if previews = [] then []
             else [ ("content", arr (List.map diff_json previews)) ])
          @
          match (request.tool_name, raw_input) with
          | Some _, Some raw -> [ ("rawInput", raw) ]
          | _ -> []) );
      ("options", arr options);
    ]

let permission_reply_of_response response =
  match field "outcome" response with
  | Some outcome
    when string_field "outcome" outcome = Some "selected" -> (
      match string_field "optionId" outcome with
      | Some "once" -> Permission.Once
      | Some "always" -> Permission.Always
      | _ -> Permission.Reject)
  | _ -> Permission.Reject

let request_permission server ~cwd request =
  match server.request_client with
  | None -> Error (internal_error "no ACP client channel")
  | Some request_client -> (
      match
        request_client "session/request_permission"
          (permission_params ~cwd request)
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
  Hashtbl.replace server.attached session.Session.id attached;
  attached

let require_attached server session_id =
  match Hashtbl.find_opt server.attached session_id with
  | Some attached -> Ok attached
  | None -> Error (session_not_found session_id)

let additional_of params =
  Option.value (array_field "additionalDirectories" params) ~default:[]
  |> List.filter_map Json.as_string

let session_params server params ~create =
  let cwd = Option.value (string_field "cwd" params) ~default:"" in
  match parse_directories ~cwd (additional_of params) with
  | Error e -> Error e
  | Ok additional -> (
      match supported_mcp_servers params with
      | Error e -> Error e
      | Ok _ ->
          let session =
            if create then
              match Session_store.create server.store () with
              | Ok session -> session
              | Error _ -> Session.create_new ()
            else Session.create_new ()
          in
          Ok (attach server session cwd additional))

let new_session server params =
  match session_params server params ~create:true with
  | Error e -> Error e
  | Ok attached ->
      Ok
        (obj
           [
             ("sessionId", str attached.session.Session.id);
             ( "configOptions",
               arr (server.config_options attached) );
           ])

let get_existing server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  let cwd = Option.value (string_field "cwd" params) ~default:"" in
  match parse_directories ~cwd (additional_of params) with
  | Error e -> Error e
  | Ok additional -> (
      match supported_mcp_servers params with
      | Error e -> Error e
      | Ok _ -> (
          match Session_store.get server.store session_id with
          | None -> Error (session_not_found session_id)
          | Some session ->
              let known_cwd =
                match Hashtbl.find_opt server.attached session_id with
                | Some attached -> attached.cwd
                | None -> cwd
              in
              if known_cwd <> cwd then
                Error
                  (session_directory_mismatch ~session_id ~cwd
                     ~directory:known_cwd)
              else Ok (attach server session cwd additional)))

let load_session server params =
  match get_existing server params with
  | Error e -> Error e
  | Ok attached ->
      Ok (obj [ ("configOptions", arr (server.config_options attached)) ])

let resume_session = load_session

let fork_session server params =
  match get_existing server params with
  | Error e -> Error e
  | Ok source -> (
      match
        Session_store.create server.store
          ~parentID:source.session.Session.id ()
      with
      | Error _ -> Error (from_unknown ())
      | Ok forked ->
          let attached =
            attach server forked source.cwd source.additional_directories
          in
          Ok
            (obj
               [
                 ("sessionId", str forked.Session.id);
                 ("configOptions", arr (server.config_options attached));
               ]))

let iso_of_ms ms =
  let seconds = Int64.to_float ms /. 1000.0 in
  let tm = Unix.gmtime seconds in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.000Z" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
    tm.Unix.tm_sec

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
               | Some cwd -> (
                   match Hashtbl.find_opt server.attached session.Session.id with
                   | Some attached -> attached.cwd = cwd
                   | None -> false))
        |> List.map (fun session ->
               let attached =
                 Hashtbl.find_opt server.attached session.Session.id
               in
               let cwd =
                 match attached with Some a -> a.cwd | None -> ""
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
                         (Option.value session.Session.title
                            ~default:"Untitled session") );
                     ("updatedAt", str (iso_of_ms session.Session.time_updated));
                   ]))
      in
      Ok (obj [ ("sessions", arr sessions) ])

let delete_session server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  ignore (Session_store.remove server.store session_id);
  Hashtbl.remove server.attached session_id;
  Ok (obj [])

let close_session server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  (match Hashtbl.find_opt server.attached session_id with
  | Some attached ->
      attached.cancelled <- true;
      (* service.ts discardUnprompted: closing a never-prompted empty
         session removes it instead of keeping it. *)
      if (not attached.prompted) && Session.count attached.session = 0 then
        ignore (Session_store.remove server.store session_id)
  | None -> ());
  Hashtbl.remove server.attached session_id;
  Ok (obj [])

let set_mode server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match require_attached server session_id with
  | Error e -> Error e
  | Ok attached -> (
      match string_field "modeId" params with
      | None -> Error (invalid_request ~field:"modeId" "modeId is required")
      | Some mode ->
          attached.session.Session.agent <- Some mode;
          Ok (obj []))

let set_config_option server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match require_attached server session_id with
  | Error e -> Error e
  | Ok attached -> (
      let config_id =
        Option.value (string_field "configId" params) ~default:""
      in
      match field "value" params with
      | Some (Json.String _) ->
          Ok
            (obj
               [ ("configOptions", arr (server.config_options attached)) ])
      | _ -> Error (unknown_config_option config_id))

let prompt server ~emit params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match require_attached server session_id with
  | Error e -> Error e
  | Ok attached -> (
      let blocks = Option.value (array_field "prompt" params) ~default:[] in
      match prepare_prompt blocks with
      | Error e -> Error e
      | Ok prepared ->
          attached.prompted <- true;
          attached.cancelled <- false;
          Session.add_user attached.session prepared.text;
          server.turn ~session_id ~prompt:prepared ~emit)

let cancel server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  (match Hashtbl.find_opt server.attached session_id with
  | Some attached -> attached.cancelled <- true
  | None -> ());
  ()

let steer server params =
  let session_id = Option.value (string_field "sessionId" params) ~default:"" in
  match Hashtbl.find_opt server.attached session_id with
  | Some _ -> Ok (obj [ ("outcome", str "injected") ])
  | None ->
      Ok
        (obj
           [
             ("outcome", str "promptRequired");
             ("reason", str "noRunningTurn");
           ])

(* --- JSON-RPC framing --- *)

let result_response id result =
  obj [ ("jsonrpc", str "2.0"); ("id", id); ("result", result) ]

let error_response id error =
  obj [ ("jsonrpc", str "2.0"); ("id", id); ("error", error_json error) ]

let method_not_found method_ =
  {
    code = -32601;
    message = "Method not found: " ^ method_;
    data = obj [];
  }

(* Handle one decoded message. Returns response lines to write, in
   order: session/update notifications emitted during a prompt come
   before the prompt response, as in the original connection. *)
let handle server message =
  let id = field "id" message in
  let method_ = string_field "method" message in
  let params = Option.value (field "params" message) ~default:(obj []) in
  let notifications = ref [] in
  let emit update =
    let session_id =
      Option.value (string_field "sessionId" params) ~default:""
    in
    notifications :=
      update_notification ~session_id update :: !notifications
  in
  let dispatch () =
    match method_ with
    | Some "initialize" ->
        server.capabilities <-
          parse_capabilities (field "clientCapabilities" params);
        Ok (initialize_result ~version:server.version params)
    | Some "authenticate" -> authenticate params
    | Some "session/new" -> new_session server params
    | Some "session/load" -> load_session server params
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
      List.rev !notifications @ [ response ]

let handle_line server line =
  let trimmed = String.trim line in
  if trimmed = "" then []
  else
    match Json.parse trimmed with
    | Error _ ->
        [
          error_response Json.Null
            { code = -32700; message = "Parse error"; data = obj [] };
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
  let request method_ params =
    let id = server.next_request_id in
    server.next_request_id <- id + 1;
    write
      (obj
         [
           ("jsonrpc", str "2.0");
           ("id", int id);
           ("method", str method_);
           ("params", params);
         ]);
    let rec await () =
      match read_line () with
      | None -> Error (internal_error "ACP client closed the connection")
      | Some line -> (
          match Json.parse (String.trim line) with
          | Ok message
            when field "id" message = Some (int id)
                 && string_field "method" message = None -> (
              match field "result" message with
              | Some result -> Ok result
              | None -> (
                  match field "error" message with
                  | Some error ->
                      Error
                        {
                          code =
                            Option.value
                              (Option.bind (field "code" error) Json.as_int)
                              ~default:(-32603);
                          message =
                            Option.value (string_field "message" error)
                              ~default:"elicitation failed";
                          data =
                            Option.value (field "data" error)
                              ~default:(obj []);
                        }
                  | None -> Error (internal_error "elicitation failed")))
          | Ok message ->
              server.queued <- server.queued @ [ message ];
              await ()
          | Error _ -> await ())
    in
    await ()
  in
  server.request_client <- Some request;
  let rec loop () =
    match server.queued with
    | message :: rest ->
        server.queued <- rest;
        List.iter write (handle server message);
        loop ()
    | [] -> (
        match read_line () with
        | Some line ->
            List.iter write (handle_line server line);
            loop ()
        | None -> ())
  in
  loop ()
