(* MCP (Model Context Protocol) client, mirroring opencode:
   - config schema: packages/schema/src/mcp.ts (LocalConfig /
     RemoteConfig / TimeoutConfig / Protocol / Status) and
     packages/schema/src/config/mcp.ts (mcp.timeout + mcp.servers);
     legacy direct entries under "mcp" migrate per
     core/src/config/normalize.ts + core/src/v1/config/migrate.ts
     (enabled -> disabled, bare-number timeout bounds every phase,
     camelCase oauth keys).
   - client: core/src/mcp/client.ts legacy initialize handshake
     (clientInfo name "opencode", roots capability), tools/list
     validation, tools/call arguments/_meta session id, result
     content mapping; stdio transport core/src/mcp/stdio.ts
     (newline-delimited JSON-RPC, host environment extended with
     the configured environment, stderr drained to a 1000-char
     tail, 16 MiB frame cap).
   - tool naming/permission: core/src/tool/mcp.ts with
     core/src/tool/runtime.ts normalizedName/effectiveName;
     permission action is the effective tool name, resources and
     save are ["*"], metadata carries the input.
   - CLI text: cli/src/commands/handlers/mcp/list.ts and add.ts.

   Remote (HTTP) transport, OAuth, the 2026-07-28 protocol
   revision, pooling, prompts/resources and elicitation are later
   sections; remote servers decode and list, but do not connect. *)

(* ---------- config ---------- *)

type timeout = {
  startup : int option;
  catalog : int option;
  execution : int option;
}

let no_timeout = { startup = None; catalog = None; execution = None }

(* client.ts DEFAULT_*_TIMEOUT *)
let default_startup_timeout = 30_000
let default_catalog_timeout = 30_000
let default_execution_timeout = 12 * 60 * 60 * 1_000

type protocol = Legacy | Auto | V2026_07_28

let protocol_to_string = function
  | Legacy -> "legacy"
  | Auto -> "auto"
  | V2026_07_28 -> "2026-07-28"

let protocol_of_string = function
  | "legacy" -> Some Legacy
  | "auto" -> Some Auto
  | "2026-07-28" -> Some V2026_07_28
  | _ -> None

type oauth = {
  client_id : string option;
  client_secret : string option;
  scope : string option;
  callback_port : int option;
  redirect_uri : string option;
  auth_server_metadata_url : string option;
}

type oauth_setting = Oauth_default | Oauth_disabled | Oauth_config of oauth

type local = {
  command : string list;
  cwd : string option;
  environment : (string * string) list option;
  disabled : bool option;
  codemode : bool option;
  timeout : timeout option;
  protocol : protocol option;
  pool : bool option;
}

type remote = {
  url : string;
  headers : (string * string) list option;
  oauth : oauth_setting;
  identity : string option;
  disabled : bool option;
  codemode : bool option;
  timeout : timeout option;
  protocol : protocol option;
  pool : bool option;
}

type server_config = Local of local | Remote of remote

type config = { timeout : timeout option; servers : (string * server_config) list }

let empty_config = { timeout = None; servers = [] }

let server_disabled = function
  | Local local -> local.disabled = Some true
  | Remote remote -> remote.disabled = Some true

(* codemode defaults to true for both shapes *)
let server_codemode = function
  | Local local -> local.codemode <> Some false
  | Remote remote -> remote.codemode <> Some false

(* plugin/mcp-codemode-defaults.ts: known Code Mode servers get
   codemode=false; PostHog gets the tools-mode header. A server with
   codemode configured is left exactly as configured. *)
let apply_codemode_defaults servers =
  let strip_trailing_slashes s =
    let len = ref (String.length s) in
    while !len > 0 && s.[!len - 1] = '/' do
      decr len
    done;
    String.sub s 0 !len
  in
  let parse_url url =
    (* scheme://host[:port]/path?query ; None when unparseable *)
    match String.index_opt url ':' with
    | Some i
      when i > 0 && String.length url > i + 2
           && String.sub url (i + 1) 2 = "//" ->
        let rest = String.sub url (i + 3) (String.length url - i - 3) in
        if rest = "" then None
        else
          let host_end =
            let rec go j =
              if j >= String.length rest then j
              else
                match rest.[j] with '/' | '?' | '#' -> j | _ -> go (j + 1)
            in
            go 0
          in
          let authority = String.sub rest 0 host_end in
          let host =
            match String.rindex_opt authority ':' with
            | Some c -> String.sub authority 0 c
            | None -> authority
          in
          let tail =
            String.sub rest host_end (String.length rest - host_end)
          in
          let path, query =
            match String.index_opt tail '?' with
            | Some q ->
                ( String.sub tail 0 q,
                  Some
                    (String.sub tail (q + 1) (String.length tail - q - 1)) )
            | None -> (
                match String.index_opt tail '#' with
                | Some h -> (String.sub tail 0 h, None)
                | None -> (tail, None))
          in
          let path =
            match String.index_opt path '#' with
            | Some h -> String.sub path 0 h
            | None -> path
          in
          Some (String.sub url 0 i, authority, host, path, query)
    | _ -> None
  in
  let is_executor_endpoint scheme authority path =
    scheme = "https" && authority = "executor.sh"
    &&
    match String.split_on_char '/' path with
    | [ ""; segment; "mcp" ] -> segment <> ""
    | _ -> false
  in
  let is_posthog_host host =
    List.mem host
      [
        "mcp.posthog.com";
        "mcp-eu.posthog.com";
        "mcp.us.posthog.com";
        "mcp.eu.posthog.com";
      ]
  in
  let has_mode_param = function
    | None -> false
    | Some query ->
        List.exists
          (fun pair ->
            pair = "mode"
            || (String.length pair > 5 && String.sub pair 0 5 = "mode="))
          (String.split_on_char '&' query)
  in
  List.map
    (fun (name, server) ->
      match server with
      | Local local when local.codemode = None ->
          ( name,
            if
              match local.command with
              | "executor" :: "mcp" :: _ -> true
              | _ -> false
            then Local { local with codemode = Some false }
            else server )
      | Remote remote when remote.codemode = None -> (
          match parse_url remote.url with
          | None -> (name, server)
          | Some (scheme, authority, host, path, query) ->
              let endpoint_path = strip_trailing_slashes path in
              let codemode =
                if is_executor_endpoint scheme authority endpoint_path
                then Some false
                else None
              in
              let headers =
                if
                  is_posthog_host host && not (has_mode_param query)
                  && not
                       (List.exists
                          (fun (key, _) ->
                            String.lowercase_ascii key
                            = "x-posthog-mcp-mode")
                          (Option.value remote.headers ~default:[]))
                then
                  Some
                    (Option.value remote.headers ~default:[]
                    @ [ ("x-posthog-mcp-mode", "tools") ])
                else remote.headers
              in
              (name, Remote { remote with codemode; headers }))
      | _ -> (name, server))
    servers

let resolve_timeout global server =
  let pick field default =
    match server with
    | Some value -> (
        match field value with
        | Some ms -> ms
        | None -> (
            match global with
            | Some value -> (
                match field value with Some ms -> ms | None -> default)
            | None -> default))
    | None -> (
        match global with
        | Some value -> (
            match field value with Some ms -> ms | None -> default)
        | None -> default)
  in
  {
    startup = Some (pick (fun t -> t.startup) default_startup_timeout);
    catalog = Some (pick (fun t -> t.catalog) default_catalog_timeout);
    execution = Some (pick (fun t -> t.execution) default_execution_timeout);
  }

(* ---------- config decoding ---------- *)

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let bool_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.Bool value) -> Some value
  | _ -> None

let string_map_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.Object entries) ->
      let pairs =
        List.filter_map
          (fun (name, value) ->
            match value with Json.String text -> Some (name, text) | _ -> None)
          entries
      in
      if List.length pairs = List.length entries then Some pairs else None
  | _ -> None

let positive_int = function
  | Json.Number _ as value -> (
      match Json.as_int value with Some n when n > 0 -> Some n | _ -> None)
  | _ -> None

(* A bare number is the V1 timeout: it bounds every phase. *)
let decode_timeout = function
  | Json.Number _ as value ->
      Option.map
        (fun ms -> { startup = Some ms; catalog = Some ms; execution = Some ms })
        (positive_int value)
  | Json.Object fields ->
      let field key =
        match List.assoc_opt key fields with
        | Some value -> positive_int value
        | None -> None
      in
      Some
        {
          startup = field "startup";
          catalog = field "catalog";
          execution = field "execution";
        }
  | _ -> None

let timeout_field fields =
  match List.assoc_opt "timeout" fields with
  | Some value -> decode_timeout value
  | None -> None

let protocol_field fields =
  match string_field fields "protocol" with
  | Some text -> protocol_of_string text
  | None -> None

(* enabled (V1) migrates to disabled; an explicit disabled wins. *)
let disabled_field fields =
  match bool_field fields "disabled" with
  | Some _ as value -> value
  | None -> Option.map not (bool_field fields "enabled")

let decode_oauth fields =
  (* snake_case is current; camelCase is the V1 spelling and wins
     when both are given (normalize.ts camelCaseLegacyOAuth). *)
  let pick snake camel =
    match string_field fields camel with
    | Some _ as value -> value
    | None -> string_field fields snake
  in
  {
    client_id = pick "client_id" "clientId";
    client_secret = pick "client_secret" "clientSecret";
    scope = string_field fields "scope";
    callback_port =
      (match
         ( List.assoc_opt "callbackPort" fields,
           List.assoc_opt "callback_port" fields )
       with
      | Some value, _ | None, Some value -> (
          match Json.as_int value with
          | Some port when port >= 1 && port <= 65535 -> Some port
          | _ -> None)
      | None, None -> None);
    redirect_uri = pick "redirect_uri" "redirectUri";
    auth_server_metadata_url = string_field fields "auth_server_metadata_url";
  }

let oauth_field fields =
  match List.assoc_opt "oauth" fields with
  | Some (Json.Bool false) -> Oauth_disabled
  | Some (Json.Object oauth) -> Oauth_config (decode_oauth oauth)
  | _ -> Oauth_default

let decode_server value =
  match value with
  | Json.Object fields -> (
      match string_field fields "type" with
      | Some "local" -> (
          match List.assoc_opt "command" fields with
          | Some (Json.Array items) ->
              let command =
                List.filter_map
                  (function Json.String text -> Some text | _ -> None)
                  items
              in
              if List.length command <> List.length items then None
              else
                Some
                  (Local
                     {
                       command;
                       cwd = string_field fields "cwd";
                       environment = string_map_field fields "environment";
                       disabled = disabled_field fields;
                       codemode = bool_field fields "codemode";
                       timeout = timeout_field fields;
                       protocol = protocol_field fields;
                       pool = bool_field fields "pool";
                     })
          | _ -> None)
      | Some "remote" -> (
          match string_field fields "url" with
          | Some url ->
              Some
                (Remote
                   {
                     url;
                     headers = string_map_field fields "headers";
                     oauth = oauth_field fields;
                     identity = string_field fields "identity";
                     disabled = disabled_field fields;
                     codemode = bool_field fields "codemode";
                     timeout = timeout_field fields;
                     protocol = protocol_field fields;
                     pool = bool_field fields "pool";
                   })
          | None -> None)
      | _ -> None)
  | _ -> None

let is_direct_legacy value =
  match value with
  | Json.Object fields ->
      string_field fields "type" = Some "local"
      || string_field fields "type" = Some "remote"
  | _ -> false

(* Decode the value of the top-level "mcp" config key. Native
   {timeout, servers} and legacy direct server entries coexist;
   native entries win on a name clash (mergeMaps legacy, native).
   Enabled-only legacy entries are omitted. *)
let decode_config value =
  match value with
  | Json.Object fields ->
      let timeout =
        match List.assoc_opt "timeout" fields with
        | Some value when not (is_direct_legacy value) -> decode_timeout value
        | _ -> None
      in
      let native =
        match List.assoc_opt "servers" fields with
        | Some (Json.Object entries) when not (is_direct_legacy (Json.Object entries)) ->
            List.filter_map
              (fun (name, server) ->
                Option.map (fun server -> (name, server)) (decode_server server))
              entries
        | _ -> []
      in
      let legacy =
        List.filter_map
          (fun (name, server) ->
            if name = "servers" || name = "timeout" then None
            else
              match server with
              | Json.Object entry
                when string_field entry "type" = None
                     && bool_field entry "enabled" <> None ->
                  None
              | _ ->
                  Option.map
                    (fun server -> (name, server))
                    (decode_server server))
          fields
      in
      let servers =
        legacy
        |> List.filter (fun (name, _) -> not (List.mem_assoc name native))
        |> fun kept -> kept @ native
      in
      { timeout; servers }
  | _ -> empty_config

let of_config config =
  match List.assoc_opt "mcp" config.Config.extra with
  | Some value -> decode_config value
  | None -> empty_config

(* ---------- config encoding (mcp add) ---------- *)

let timeout_to_json timeout =
  let fields =
    List.filter_map
      (fun (key, value) ->
        Option.map (fun ms -> (key, Json.Number (string_of_int ms))) value)
      [
        ("startup", timeout.startup);
        ("catalog", timeout.catalog);
        ("execution", timeout.execution);
      ]
  in
  Json.Object fields

let string_map_to_json pairs =
  Json.Object (List.map (fun (key, value) -> (key, Json.String value)) pairs)

let oauth_to_json oauth =
  Json.Object
    (List.filter_map
       (fun (key, value) -> Option.map (fun text -> (key, Json.String text)) value)
       [
         ("client_id", oauth.client_id);
         ("client_secret", oauth.client_secret);
         ("scope", oauth.scope);
         ("redirect_uri", oauth.redirect_uri);
         ("auth_server_metadata_url", oauth.auth_server_metadata_url);
       ]
    @
    match oauth.callback_port with
    | Some port -> [ ("callback_port", Json.Number (string_of_int port)) ]
    | None -> [])

let server_to_json = function
  | Local local ->
      Json.Object
        ([
           ("type", Json.String "local");
           ( "command",
             Json.Array (List.map (fun arg -> Json.String arg) local.command) );
         ]
        @ List.filter_map
            (fun (key, value) ->
              Option.map (fun text -> (key, Json.String text)) value)
            [ ("cwd", local.cwd) ]
        @ (match local.environment with
          | Some pairs -> [ ("environment", string_map_to_json pairs) ]
          | None -> [])
        @ List.filter_map
            (fun (key, value) -> Option.map (fun flag -> (key, Json.Bool flag)) value)
            [
              ("disabled", local.disabled);
              ("codemode", local.codemode);
              ("pool", local.pool);
            ]
        @ (match local.timeout with
          | Some timeout -> [ ("timeout", timeout_to_json timeout) ]
          | None -> [])
        @
        match local.protocol with
        | Some protocol -> [ ("protocol", Json.String (protocol_to_string protocol)) ]
        | None -> [])
  | Remote remote ->
      Json.Object
        ([ ("type", Json.String "remote"); ("url", Json.String remote.url) ]
        @ (match remote.headers with
          | Some pairs -> [ ("headers", string_map_to_json pairs) ]
          | None -> [])
        @ (match remote.oauth with
          | Oauth_default -> []
          | Oauth_disabled -> [ ("oauth", Json.Bool false) ]
          | Oauth_config oauth -> [ ("oauth", oauth_to_json oauth) ])
        @ List.filter_map
            (fun (key, value) ->
              Option.map (fun text -> (key, Json.String text)) value)
            [ ("identity", remote.identity) ]
        @ List.filter_map
            (fun (key, value) -> Option.map (fun flag -> (key, Json.Bool flag)) value)
            [
              ("disabled", remote.disabled);
              ("codemode", remote.codemode);
              ("pool", remote.pool);
            ]
        @ (match remote.timeout with
          | Some timeout -> [ ("timeout", timeout_to_json timeout) ]
          | None -> [])
        @
        match remote.protocol with
        | Some protocol -> [ ("protocol", Json.String (protocol_to_string protocol)) ]
        | None -> [])

(* ---------- status and mcp list ---------- *)

type status =
  | Connected
  | Pending
  | Disabled
  | Failed of string
  | Needs_auth of string

type server_status = { name : string; status : status; title : string option }

let status_to_string = function
  | Connected -> "connected"
  | Pending -> "pending"
  | Disabled -> "disabled"
  | Failed _ -> "failed"
  | Needs_auth _ -> "needs_auth"

(* list.ts: sorted by name, icon + padded name + two spaces +
   description; empty is "No MCP servers configured". *)
let render_list servers =
  let servers =
    List.sort (fun a b -> String.compare a.name b.name) servers
  in
  match servers with
  | [] -> "No MCP servers configured\n"
  | _ ->
      let width =
        List.fold_left (fun acc server -> max acc (String.length server.name)) 0 servers
      in
      let icon = function
        | Connected -> "✓"
        | Needs_auth _ -> "⚠"
        | Failed _ -> "✗"
        | Pending | Disabled -> "○"
      in
      let describe = function
        | Needs_auth _ -> "needs authentication"
        | Failed error -> "failed: " ^ error
        | status -> status_to_string status
      in
      servers
      |> List.map (fun server ->
             Printf.sprintf "%s %-*s  %s" (icon server.status) width server.name
               (describe server.status))
      |> String.concat "\n"
      |> fun text -> text ^ "\n"

(* ---------- mcp add ---------- *)

type add_input = {
  name : string;
  command : string list;
  url : string option;
  headers : (string * string) list option;
  environment : (string * string) list option;
  global : bool;
}

let url_can_parse url =
  match String.index_opt url ':' with
  | Some index when index > 0 ->
      let scheme = String.sub url 0 index in
      String.length scheme > 0
      && (let first = scheme.[0] in
          (first >= 'a' && first <= 'z') || (first >= 'A' && first <= 'Z'))
      && String.for_all
           (fun c ->
             (c >= 'a' && c <= 'z')
             || (c >= 'A' && c <= 'Z')
             || (c >= '0' && c <= '9')
             || c = '+' || c = '-' || c = '.')
           scheme
      && String.length url > index + 1
  | _ -> false

(* add.ts validation order and wording. *)
let add_server input =
  let has_command = input.command <> [] in
  match input.url with
  | Some _ when has_command ->
      Error "Provide either --url <url> or a command after --, not both"
  | None when not has_command ->
      Error "Provide either --url <url> or a command after --"
  | Some url when not (url_can_parse url) -> Error ("Invalid URL: " ^ url)
  | Some _ when input.environment <> None ->
      Error "--env is only valid for local MCP servers"
  | None when input.headers <> None ->
      Error "--header is only valid for remote MCP servers"
  | Some url ->
      Ok
        (Remote
           {
             url;
             headers = input.headers;
             oauth = Oauth_default;
             identity = None;
             disabled = None;
             codemode = None;
             timeout = None;
             protocol = None;
             pool = None;
           })
  | None ->
      Ok
        (Local
           {
             command = input.command;
             cwd = None;
             environment = input.environment;
             disabled = None;
             codemode = None;
             timeout = None;
             protocol = None;
             pool = None;
           })

(* add.ts resolveConfigPath candidates, in order. *)
let config_candidates directory =
  [
    Filename.concat directory "opencode.json";
    Filename.concat directory "opencode.jsonc";
    Filename.concat (Filename.concat directory ".opencode") "opencode.json";
    Filename.concat (Filename.concat directory ".opencode") "opencode.jsonc";
  ]

let resolve_config_path directory =
  let candidates = config_candidates directory in
  match
    List.find_opt
      (fun path ->
        try (Unix.stat path).Unix.st_kind = Unix.S_REG with _ -> false)
      candidates
  with
  | Some path -> path
  | None -> List.hd candidates

let set_field fields key value =
  if List.mem_assoc key fields then
    List.map (fun (name, old) -> if name = key then (name, value) else (name, old)) fields
  else fields @ [ (key, value) ]

(* Pure form of add.ts write(): set mcp.servers.<name> in the
   config document. The original edits JSONC in place preserving
   comments/formatting; here the document round-trips through the
   JSON printer, so comments are not preserved. *)
let add_to_config_text text name server =
  let document =
    match Json.parse text with
    | Ok (Json.Object fields) -> fields
    | Ok _ -> []
    | Error _ -> []
  in
  let mcp_fields =
    match List.assoc_opt "mcp" document with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let server_fields =
    match List.assoc_opt "servers" mcp_fields with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let mcp_fields =
    set_field mcp_fields "servers"
      (Json.Object (set_field server_fields name (server_to_json server)))
  in
  Json.to_string_pretty (Json.Object (set_field document "mcp" (Json.Object mcp_fields)))
  ^ "\n"

let added_message name config_path =
  Printf.sprintf "MCP server \"%s\" added to %s\n" name config_path

(* ---------- tool naming and permission ---------- *)

(* runtime.ts normalizedName *)
let normalized_name name =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_' || c = '-'
      then c
      else '_')
    name

(* tool/mcp.ts namespace + name *)
let namespace server = normalized_name server

let tool_name server tool =
  String.map (fun c -> if c = '.' then '_' else c) (namespace server)
  ^ "_" ^ normalized_name tool

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
  metadata_input : Json.t;
}

let permission_request ~server ~tool ~input =
  {
    action = tool_name server tool;
    resources = [ "*" ];
    save = [ "*" ];
    metadata_input = input;
  }

(* ---------- JSON-RPC stdio client ---------- *)

type tool = {
  server : string;
  name : string;
  title : string option;
  description : string option;
  input_schema : Json.t;
  output_schema : Json.t option;
  annotations : Json.t option;
  codemode : bool;
}

type content =
  | Text of string
  | Media of { data : string; mime_type : string; uri : string option }

type call_result = {
  is_error : bool;
  content : content list;
  blocks : Json.t list;
  structured : Json.t option;
  meta : Json.t option;
}

type client = {
  name : string;
  directory : string;
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  stderr : Unix.file_descr;
  mutable stderr_tail : string;
  mutable buffer : string;
  mutable next_id : int;
  mutable protocol_version : string option;
  mutable server_info : Json.t option;
  mutable capabilities : Json.t option;
  mutable closed : bool;
}

let max_frame_bytes = 16 * 1024 * 1024
let stderr_tail_bytes = 1_000

let drain_stderr client =
  let chunk = Bytes.create 4096 in
  let rec loop () =
    match Unix.read client.stderr chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | count ->
        let text = client.stderr_tail ^ Bytes.sub_string chunk 0 count in
        let length = String.length text in
        client.stderr_tail <-
          (if length > stderr_tail_bytes then
             String.sub text (length - stderr_tail_bytes) stderr_tail_bytes
           else text);
        loop ()
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
    | exception _ -> ()
  in
  loop ()

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      loop (offset + written)
  in
  loop 0

let send_json client value =
  if client.closed then Error "Not connected"
  else
    try
      write_all client.stdin (Json.to_string value ^ "\n");
      Ok ()
    with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)

let exited_message client =
  drain_stderr client;
  let code =
    match Unix.waitpid [ Unix.WNOHANG ] client.pid with
    | 0, _ -> None
    | _, Unix.WEXITED code -> Some code
    | _, Unix.WSIGNALED _ | _, Unix.WSTOPPED _ -> None
    | exception _ -> None
  in
  let exited =
    match code with
    | Some code -> Printf.sprintf "MCP server process exited with code %d" code
    | None -> "MCP server process exited"
  in
  let output = String.trim client.stderr_tail in
  if output = "" then exited else exited ^ ": " ^ output

(* Read one newline-delimited frame before the deadline. *)
let read_frame client ~deadline =
  let rec find_newline () =
    match String.index_opt client.buffer '\n' with
    | Some index ->
        let line = String.sub client.buffer 0 index in
        client.buffer <-
          String.sub client.buffer (index + 1)
            (String.length client.buffer - index - 1);
        let line =
          if String.length line > 0 && line.[String.length line - 1] = '\r' then
            String.sub line 0 (String.length line - 1)
          else line
        in
        if String.trim line = "" then find_newline () else Ok line
    | None ->
        if String.length client.buffer > max_frame_bytes then
          Error
            (Printf.sprintf
               "MCP server %s wrote more than 16 MiB to stdout without a \
                message boundary"
               client.name)
        else
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0.0 then Error "timeout"
          else
            match Unix.select [ client.stdout ] [] [] remaining with
            | [], _, _ -> Error "timeout"
            | _ -> (
                let chunk = Bytes.create 65536 in
                match Unix.read client.stdout chunk 0 (Bytes.length chunk) with
                | 0 -> Error (exited_message client)
                | count ->
                    client.buffer <-
                      client.buffer ^ Bytes.sub_string chunk 0 count;
                    find_newline ()
                | exception Unix.Unix_error (error, _, _) ->
                    Error (Unix.error_message error))
  in
  find_newline ()

let file_uri path =
  let path =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path
  in
  "file://" ^ path

(* Answer server-initiated requests the way client.ts does:
   roots/list returns the workspace directory; anything else is
   method-not-found. Notifications are dropped. *)
let handle_server_message client message =
  match message with
  | Json.Object fields -> (
      match (List.assoc_opt "id" fields, List.assoc_opt "method" fields) with
      | Some id, Some (Json.String "roots/list") ->
          ignore
            (send_json client
               (Json.Object
                  [
                    ("jsonrpc", Json.String "2.0");
                    ("id", id);
                    ( "result",
                      Json.Object
                        [
                          ( "roots",
                            Json.Array
                              [
                                Json.Object
                                  [
                                    ("uri", Json.String (file_uri client.directory));
                                  ];
                              ] );
                        ] );
                  ]))
      | Some id, Some (Json.String "ping") ->
          ignore
            (send_json client
               (Json.Object
                  [
                    ("jsonrpc", Json.String "2.0");
                    ("id", id);
                    ("result", Json.Object []);
                  ]))
      | Some id, Some (Json.String method_name) ->
          ignore
            (send_json client
               (Json.Object
                  [
                    ("jsonrpc", Json.String "2.0");
                    ("id", id);
                    ( "error",
                      Json.Object
                        [
                          ("code", Json.Number "-32601");
                          ("message", Json.String ("Method not found: " ^ method_name));
                        ] );
                  ]))
      | _ -> ())
  | _ -> ()

let request client ~timeout_ms method_name params =
  let id = client.next_id in
  client.next_id <- id + 1;
  let message =
    Json.Object
      [
        ("jsonrpc", Json.String "2.0");
        ("id", Json.Number (string_of_int id));
        ("method", Json.String method_name);
        ("params", params);
      ]
  in
  match send_json client message with
  | Error _ as error -> error
  | Ok () ->
      let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.0) in
      let rec await () =
        match read_frame client ~deadline with
        | Error "timeout" ->
            Error
              (Printf.sprintf "MCP request %s timed out after %dms" method_name
                 timeout_ms)
        | Error _ as error -> error
        | Ok line -> (
            match Json.parse line with
            | Error error ->
                Error
                  (Printf.sprintf "Invalid MCP stdio message from %s: %s"
                     client.name (Json.error_to_string error))
            | Ok (Json.Object fields as message) -> (
                match List.assoc_opt "id" fields with
                | Some (Json.Number raw) when int_of_string_opt raw = Some id -> (
                    match List.assoc_opt "error" fields with
                    | Some (Json.Object error) ->
                        let text =
                          match List.assoc_opt "message" error with
                          | Some (Json.String text) -> text
                          | _ -> Json.to_string (Json.Object error)
                        in
                        Error text
                    | _ -> (
                        match List.assoc_opt "result" fields with
                        | Some result -> Ok result
                        | None -> Ok Json.Null))
                | _ ->
                    handle_server_message client message;
                    await ())
            | Ok _ -> await ())
      in
      await ()

let notify client method_name params =
  send_json client
    (Json.Object
       [
         ("jsonrpc", Json.String "2.0");
         ("method", Json.String method_name);
         ("params", params);
       ])

let resolve_cwd directory cwd =
  match cwd with
  | None -> directory
  | Some path ->
      let path =
        if path = "~" then Sys.getenv_opt "HOME" |> Option.value ~default:path
        else if String.length path > 2 && String.sub path 0 2 = "~/" then
          match Sys.getenv_opt "HOME" with
          | Some home -> Filename.concat home (String.sub path 2 (String.length path - 2))
          | None -> path
        else path
      in
      if Filename.is_relative path then Filename.concat directory path else path

let spawn ~directory ~name (local : local) =
  match local.command with
  | [] -> Error "MCP local server command is empty"
  | program :: _ ->
      let stdin_read, stdin_write = Unix.pipe () in
      let stdout_read, stdout_write = Unix.pipe () in
      let stderr_read, stderr_write = Unix.pipe () in
      Unix.set_nonblock stderr_read;
      let cwd = resolve_cwd directory local.cwd in
      let environment =
        let host = Unix.environment () |> Array.to_list in
        let overrides =
          Option.value ~default:[] local.environment
          |> List.map (fun (key, value) -> key ^ "=" ^ value)
        in
        let overridden =
          List.map
            (fun entry ->
              match String.index_opt entry '=' with
              | Some index -> String.sub entry 0 index
              | None -> entry)
            overrides
        in
        host
        |> List.filter (fun entry ->
               match String.index_opt entry '=' with
               | Some index ->
                   not (List.mem (String.sub entry 0 index) overridden)
               | None -> true)
        |> fun kept -> Array.of_list (kept @ overrides)
      in
      (match Unix.fork () with
      | 0 ->
          (* child *)
          (try
             Unix.dup2 stdin_read Unix.stdin;
             Unix.dup2 stdout_write Unix.stdout;
             Unix.dup2 stderr_write Unix.stderr;
             List.iter Unix.close
               [ stdin_read; stdin_write; stdout_read; stdout_write; stderr_read; stderr_write ];
             Unix.chdir cwd;
             Unix.execvpe program (Array.of_list local.command) environment
           with _ -> ());
          Unix._exit 127
      | pid ->
          Unix.close stdin_read;
          Unix.close stdout_write;
          Unix.close stderr_write;
          Ok
            {
              name;
              directory;
              pid;
              stdin = stdin_write;
              stdout = stdout_read;
              stderr = stderr_read;
              stderr_tail = "";
              buffer = "";
              next_id = 1;
              protocol_version = None;
              server_info = None;
              capabilities = None;
              closed = false;
            }
      | exception Unix.Unix_error (error, _, _) ->
          List.iter
            (fun fd -> try Unix.close fd with _ -> ())
            [ stdin_read; stdin_write; stdout_read; stdout_write; stderr_read; stderr_write ];
          Error (Unix.error_message error))

(* Legacy initialize handshake. The SDK negotiates the newest
   legacy revision the server accepts; we offer 2025-11-25, the
   newest legacy revision named in client.ts. *)
let legacy_protocol_version = "2025-11-25"

let initialize ?(version = "unknown") ?(elicitation = false) ~timeout_ms client =
  let capabilities =
    Json.Object
      ((if elicitation then
          [
            ( "elicitation",
              Json.Object [ ("form", Json.Object []); ("url", Json.Object []) ] );
          ]
        else [])
      @ [ ("roots", Json.Object []) ])
  in
  let params =
    Json.Object
      [
        ("protocolVersion", Json.String legacy_protocol_version);
        ("capabilities", capabilities);
        ( "clientInfo",
          Json.Object
            [ ("name", Json.String "opencode"); ("version", Json.String version) ] );
      ]
  in
  match request client ~timeout_ms "initialize" params with
  | Error _ as error -> error
  | Ok result ->
      (match result with
      | Json.Object fields ->
          client.protocol_version <-
            (match List.assoc_opt "protocolVersion" fields with
            | Some (Json.String text) -> Some text
            | _ -> None);
          client.server_info <- List.assoc_opt "serverInfo" fields;
          client.capabilities <- List.assoc_opt "capabilities" fields
      | _ -> ());
      notify client "notifications/initialized" (Json.Object [])

let server_title client =
  match client.server_info with
  | Some (Json.Object fields) -> (
      match List.assoc_opt "title" fields with
      | Some (Json.String title) -> Some title
      | _ -> None)
  | _ -> None

let connect_local ?version ~directory ~name ~global_timeout (local : local) =
  if local.disabled = Some true then Error "disabled"
  else
    match spawn ~directory ~name local with
    | Error _ as error -> error
    | Ok client ->
        let timeout = resolve_timeout global_timeout local.timeout in
        let startup = Option.value ~default:default_startup_timeout timeout.startup in
        (match initialize ?version ~timeout_ms:startup client with
        | Ok () -> Ok client
        | Error message ->
            (try Unix.close client.stdin with _ -> ());
            (try Unix.kill client.pid Sys.sigterm with _ -> ());
            Error message)

let close client =
  if not client.closed then begin
    client.closed <- true;
    (try Unix.close client.stdin with _ -> ());
    let deadline = Unix.gettimeofday () +. 2.0 in
    let rec wait () =
      match Unix.waitpid [ Unix.WNOHANG ] client.pid with
      | 0, _ ->
          if Unix.gettimeofday () < deadline then begin
            Unix.sleepf 0.02;
            wait ()
          end
          else begin
            (try Unix.kill client.pid Sys.sigterm with _ -> ());
            let deadline = Unix.gettimeofday () +. 2.0 in
            let rec force () =
              match Unix.waitpid [ Unix.WNOHANG ] client.pid with
              | 0, _ ->
                  if Unix.gettimeofday () < deadline then begin
                    Unix.sleepf 0.02;
                    force ()
                  end
                  else begin
                    (try Unix.kill client.pid Sys.sigkill with _ -> ());
                    ignore (Unix.waitpid [] client.pid)
                  end
              | _ -> ()
              | exception _ -> ()
            in
            force ()
          end
      | _ -> ()
      | exception _ -> ()
    in
    wait ();
    (try Unix.close client.stdout with _ -> ());
    (try Unix.close client.stderr with _ -> ())
  end

let advertised client capability =
  match client.capabilities with
  | Some (Json.Object fields) -> List.mem_assoc capability fields
  | _ -> true

(* tools/list with cursor pagination and client.ts validation:
   malformed tools are skipped, inputSchema is normalized to
   type object with properties/required kept when well-typed. *)
let decode_tool ~server ~codemode value =
  match value with
  | Json.Object fields -> (
      match List.assoc_opt "name" fields with
      | Some (Json.String name) when name <> "" -> (
          match List.assoc_opt "inputSchema" fields with
          | Some (Json.Object schema) -> (
              match List.assoc_opt "type" schema with
              | Some (Json.String "object") | None ->
                  let rest =
                    List.filter
                      (fun (key, _) ->
                        key <> "type" && key <> "properties" && key <> "required")
                      schema
                  in
                  let properties =
                    match List.assoc_opt "properties" schema with
                    | Some (Json.Object _ as value) -> [ ("properties", value) ]
                    | _ -> []
                  in
                  let required =
                    match List.assoc_opt "required" schema with
                    | Some (Json.Array items)
                      when List.for_all
                             (function Json.String _ -> true | _ -> false)
                             items ->
                        [ ("required", Json.Array items) ]
                    | _ -> []
                  in
                  let optional_string key =
                    match List.assoc_opt key fields with
                    | Some (Json.String text) -> Some text
                    | _ -> None
                  in
                  let optional_object key =
                    match List.assoc_opt key fields with
                    | Some (Json.Object _ as value) -> Some value
                    | _ -> None
                  in
                  Some
                    {
                      server;
                      name;
                      title = optional_string "title";
                      description = optional_string "description";
                      input_schema =
                        Json.Object
                          ([ ("type", Json.String "object") ] @ properties @ required @ rest);
                      output_schema = optional_object "outputSchema";
                      annotations = optional_object "annotations";
                      codemode;
                    }
              | _ -> None)
          | _ -> None)
      | _ -> None)
  | _ -> None

let tools_list ?(codemode = true) ~timeout_ms client =
  if not (advertised client "tools") then Ok []
  else
    let rec page cursor acc =
      let params =
        match cursor with
        | Some cursor -> Json.Object [ ("cursor", Json.String cursor) ]
        | None -> Json.Object []
      in
      match request client ~timeout_ms "tools/list" params with
      | Error _ as error -> error
      | Ok (Json.Object fields) ->
          let tools =
            match List.assoc_opt "tools" fields with
            | Some (Json.Array items) ->
                List.filter_map (decode_tool ~server:client.name ~codemode) items
            | _ -> []
          in
          let acc = acc @ tools in
          (match List.assoc_opt "nextCursor" fields with
          | Some (Json.String cursor) when cursor <> "" -> page (Some cursor) acc
          | _ -> Ok acc)
      | Ok _ -> Ok acc
    in
    page None []

(* client.ts toCallToolResult content mapping. *)
let decode_content blocks =
  List.filter_map
    (fun block ->
      match block with
      | Json.Object fields -> (
          match List.assoc_opt "type" fields with
          | Some (Json.String "text") -> (
              match List.assoc_opt "text" fields with
              | Some (Json.String text) -> Some (Text text)
              | _ -> None)
          | Some (Json.String ("image" | "audio")) -> (
              match (List.assoc_opt "data" fields, List.assoc_opt "mimeType" fields) with
              | Some (Json.String data), Some (Json.String mime_type) ->
                  Some (Media { data; mime_type; uri = None })
              | _ -> None)
          | Some (Json.String "resource_link") -> (
              match List.assoc_opt "uri" fields with
              | Some (Json.String uri) -> Some (Text uri)
              | _ -> None)
          | Some (Json.String "resource") -> (
              match List.assoc_opt "resource" fields with
              | Some (Json.Object resource) -> (
                  match List.assoc_opt "text" resource with
                  | Some (Json.String text) -> Some (Text text)
                  | _ -> (
                      match
                        ( List.assoc_opt "blob" resource,
                          List.assoc_opt "mimeType" resource,
                          List.assoc_opt "uri" resource )
                      with
                      | Some (Json.String data), Some (Json.String mime_type), uri ->
                          Some
                            (Media
                               {
                                 data;
                                 mime_type;
                                 uri =
                                   (match uri with
                                   | Some (Json.String uri) -> Some uri
                                   | _ -> None);
                               })
                      | _, _, Some (Json.String uri) -> Some (Text uri)
                      | _ -> None))
              | _ -> None)
          | _ -> None)
      | _ -> None)
    blocks

let tools_call ?session_id ~timeout_ms client ~name ~arguments =
  let params =
    Json.Object
      ([
         ("name", Json.String name);
         ("arguments", Option.value ~default:(Json.Object []) arguments);
       ]
      @
      match session_id with
      | Some session_id ->
          [
            ( "_meta",
              Json.Object [ ("ai.opencode/sessionID", Json.String session_id) ] );
          ]
      | None -> [])
  in
  match request client ~timeout_ms "tools/call" params with
  | Error _ as error -> error
  | Ok (Json.Object fields) ->
      let blocks =
        match List.assoc_opt "content" fields with
        | Some (Json.Array items) -> items
        | _ -> []
      in
      Ok
        {
          is_error =
            (match List.assoc_opt "isError" fields with
            | Some (Json.Bool flag) -> flag
            | _ -> false);
          content = decode_content blocks;
          blocks;
          structured = List.assoc_opt "structuredContent" fields;
          meta =
            (match List.assoc_opt "_meta" fields with
            | Some (Json.Object _ as value) -> Some value
            | _ -> None);
        }
  | Ok _ ->
      Ok
        {
          is_error = false;
          content = [];
          blocks = [];
          structured = None;
          meta = None;
        }

(* tool/mcp.ts execute: permission first (action is the effective
   name, resources/save ["*"]), then the call; an isError result
   becomes a tool failure with the joined text, the structured
   content, or "MCP tool returned an error". *)
let execute_tool ~authorize ?session_id ~timeout_ms client ~tool ~input =
  let request =
    permission_request ~server:client.name ~tool ~input:(Option.value ~default:(Json.Object []) input)
  in
  match authorize request with
  | Error _ as error -> error
  | Ok () -> (
      match tools_call ?session_id ~timeout_ms client ~name:tool ~arguments:input with
      | Error _ as error -> error
      | Ok result ->
          if result.is_error then
            let text =
              result.content
              |> List.filter_map (function Text text -> Some text | Media _ -> None)
              |> String.concat "\n"
              |> String.trim
            in
            let message =
              match result.structured with
              | Some structured when text = "" -> Json.to_string structured
              | _ -> if text = "" then "MCP tool returned an error" else text
            in
            Error message
          else Ok result)
