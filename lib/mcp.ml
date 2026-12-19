let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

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

   Prompts/resources (prompts/list, prompts/get, resources/list,
   resources/templates/list, resources/read) and elicitation
   (elicitation/create form + url, notifications/elicitation/complete)
   mirror core/src/mcp/client.ts + index.ts: unadvertised catalogs
   list empty without a request, readResource resolves to None when
   resources are unadvertised, prompt arguments default to {}.
   The 2026-07-28 revision (client.ts versionNegotiation): auto
   probes server/discover (5s, capped by startup) and falls back
   to the legacy initialize handshake when the probe is refused,
   unanswered, or the process exits on it; a pinned 2026-07-28
   server that does not offer it fails naming what it supports.
   Modern requests carry the protocol envelope in params._meta,
   input arrives as an input_required result the client answers
   and retries (elicitation form/url, roots/list), and list
   changes arrive on a subscriptions/listen stream that reopens
   with backoff and relists after a drop. A reader thread owns
   stdout so elicitation asks and list-changed notifications are
   handled while requests are in flight. Pooling lives in
   mcp_wiring.ml (pool.ts). *)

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
  (* add.ts: empty --url is falsy, treated as not provided. *)
  let url = match input.url with Some "" -> None | url -> url in
  match url with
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

(* add.ts write(): set mcp.servers.<name> in the config document,
   editing the JSONC in place so comments/formatting survive. *)
let add_to_config_text text name server =
  match
    Jsonc_edit.modify text [ "mcp"; "servers"; name ]
      (server_to_json server)
  with
  | Some updated ->
      if String.ends_with ~suffix:"\n" updated then updated
      else updated ^ "\n"
  | None ->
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
      Json.to_string_pretty
        (Json.Object (set_field document "mcp" (Json.Object mcp_fields)))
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
  meta : Json.t option;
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


(* ---------- prompts / resources (client.ts Connection) ---------- *)

type prompt_argument = {
  name : string;
  title : string option;
  description : string option;
  required : bool option;
}

type prompt = {
  server : string;
  name : string;
  title : string option;
  description : string option;
  arguments : prompt_argument list;
  raw : Json.t;
}

type resource = {
  server : string;
  name : string;
  uri : string;
  title : string option;
  description : string option;
  mime_type : string option;
  raw : Json.t;
}

type resource_template = {
  server : string;
  name : string;
  uri_template : string;
  title : string option;
  description : string option;
  mime_type : string option;
  raw : Json.t;
}

type prompt_message = { role : string; content : Json.t }

type prompt_result = {
  description : string option;
  messages : prompt_message list;
  raw : Json.t;
}

(* schema/mcp.ts ResourceContentPart; _meta is carried verbatim
   (MCP Apps keep a view's CSP/permissions there). *)
type resource_content_part =
  | Resource_text of {
      uri : string;
      text : string;
      mime_type : string option;
      meta : Json.t option;
    }
  | Resource_blob of {
      uri : string;
      blob : string;
      mime_type : string option;
      meta : Json.t option;
    }

type resource_content = {
  server : string;
  uri : string;
  contents : resource_content_part list;
}

(* ---------- elicitation (index.ts elicitation handler) ---------- *)

(* Location-scoped, not Session-scoped: the sentinel owner. *)
let global_elicitation_session_id = "global"
let url_elicitation_field_key = "elicitation"

type form_request = {
  id : string option;
  session_id : string;
  title : string;
  metadata : Json.t;
  fields : Auth_login.form_field list;
}

type form_state =
  | Answered of (string * Json.t) list
  | Not_answered

type elicitation_handler = {
  ask : form_request -> form_state;
  complete : server:string -> elicitation_id:string -> unit;
  new_form_id : unit -> string;
}

let machine_title text =
  let lower = String.lowercase_ascii (String.trim text) in
  List.exists
    (fun word ->
      lower = word
      || (String.length lower > String.length word
          && String.sub lower 0 (String.length word) = word
          && (let rest =
                String.sub lower (String.length word)
                  (String.length lower - String.length word)
              in
              String.length rest > 5
              && (String.sub rest 0 6 = " with "
                  || String.sub rest 0 4 = " in "))))
    [ "boolean"; "string"; "number"; "integer"; "array"; "object" ]

(* index.ts toElicitationField. *)
let to_elicitation_field key property required =
  let fields =
    match property with Json.Object fields -> fields | _ -> []
  in
  let opt_string name = string_field fields name in
  let title =
    match opt_string "title" with
    | Some title when not (machine_title title) -> Some title
    | _ -> (
        match opt_string "description" with
        | Some _ as description -> description
        | None -> Some key)
  in
  let description =
    match opt_string "description" with
    | Some description when Some description <> title -> Some description
    | _ -> None
  in
  let base =
    Auth_login.form_field ~key ?title ?description ~required
      (Option.value ~default:"string" (opt_string "type"))
  in
  let opt_int name =
    match List.assoc_opt name fields with
    | Some value -> Json.as_int value
    | None -> None
  in
  let opt_float name =
    match List.assoc_opt name fields with
    | Some (Json.Number text) -> float_of_string_opt text
    | _ -> None
  in
  match opt_string "type" with
  | Some "boolean" ->
      { base with Auth_login.default = List.assoc_opt "default" fields }
  | Some ("number" | "integer" as kind) ->
      {
        base with
        Auth_login.field_type = kind;
        minimum = opt_float "minimum";
        maximum = opt_float "maximum";
        default = List.assoc_opt "default" fields;
      }
  | Some "array" ->
      let items =
        match List.assoc_opt "items" fields with
        | Some (Json.Object items) -> items
        | _ -> []
      in
      let options =
        match List.assoc_opt "anyOf" items with
        | Some (Json.Array choices) ->
            List.filter_map
              (function
                | Json.Object choice -> (
                    match
                      ( string_field choice "const",
                        string_field choice "title" )
                    with
                    | Some value, Some label -> Some (value, label)
                    | _ -> None)
                | _ -> None)
              choices
        | _ -> (
            match List.assoc_opt "enum" items with
            | Some (Json.Array values) ->
                List.filter_map
                  (function
                    | Json.String value -> Some (value, value) | _ -> None)
                  values
            | _ -> [])
      in
      {
        base with
        Auth_login.field_type = "multiselect";
        options;
        custom = false;
        min_items = opt_int "minItems";
        max_items = opt_int "maxItems";
        default = List.assoc_opt "default" fields;
      }
  | _ ->
      let options =
        match List.assoc_opt "oneOf" fields with
        | Some (Json.Array choices) ->
            List.filter_map
              (function
                | Json.Object choice -> (
                    match
                      ( string_field choice "const",
                        string_field choice "title" )
                    with
                    | Some value, Some label -> Some (value, label)
                    | _ -> None)
                | _ -> None)
              choices
        | _ -> (
            match List.assoc_opt "enum" fields with
            | Some (Json.Array values) ->
                let names =
                  match List.assoc_opt "enumNames" fields with
                  | Some (Json.Array names) ->
                      List.map
                        (function Json.String name -> Some name | _ -> None)
                        names
                  | _ -> []
                in
                List.mapi
                  (fun index value ->
                    match value with
                    | Json.String value ->
                        Some
                          ( value,
                            Option.value
                              (Option.join (List.nth_opt names index))
                              ~default:value )
                    | _ -> None)
                  values
                |> List.filter_map Fun.id
            | _ -> [])
      in
      {
        base with
        Auth_login.field_type = "string";
        format = opt_string "format";
        min_length = opt_int "minLength";
        max_length = opt_int "maxLength";
        default = List.assoc_opt "default" fields;
        options;
        custom = false;
      }

(* elicitation/create params -> ElicitResult JSON. URL mode asks an
   external field; form mode maps requestedSchema properties in
   order, an empty schema accepts with empty content unasked. *)
let handle_elicitation ~server handler params =
  let fields = match params with Json.Object fields -> fields | _ -> [] in
  let message = Option.value ~default:"" (string_field fields "message") in
  let title = server ^ " is requesting input" in
  match string_field fields "mode" with
  | Some "url" ->
      let elicitation_id = string_field fields "elicitationId" in
      let state =
        handler.ask
          {
            id = Some (handler.new_form_id ());
            session_id = global_elicitation_session_id;
            title;
            metadata =
              Json.Object
                ([
                   ("kind", Json.String "mcp-elicitation");
                   ("server", Json.String server);
                 ]
                @ (match elicitation_id with
                   | Some id -> [ ("elicitationID", Json.String id) ]
                   | None -> [])
                @ [ ("message", Json.String message) ]);
            fields =
              [
                Auth_login.form_field ~key:url_elicitation_field_key
                  ?url:(string_field fields "url") "external";
              ];
          }
      in
      Json.Object
        [
          ( "action",
            Json.String
              (match state with Answered _ -> "accept" | Not_answered -> "cancel") );
        ]
  | _ ->
      let schema =
        match List.assoc_opt "requestedSchema" fields with
        | Some (Json.Object schema) -> schema
        | _ -> []
      in
      let properties =
        match List.assoc_opt "properties" schema with
        | Some (Json.Object properties) -> properties
        | _ -> []
      in
      (match properties with
      | [] ->
          Json.Object
            [ ("action", Json.String "accept"); ("content", Json.Object []) ]
      | _ ->
          let required =
            match List.assoc_opt "required" schema with
            | Some (Json.Array items) ->
                List.filter_map
                  (function Json.String name -> Some name | _ -> None)
                  items
            | _ -> []
          in
          let state =
            handler.ask
              {
                id = None;
                session_id = global_elicitation_session_id;
                title;
                metadata =
                  Json.Object
                    [
                      ("kind", Json.String "mcp-elicitation");
                      ("server", Json.String server);
                      ("message", Json.String message);
                    ];
                fields =
                  List.map
                    (fun (key, property) ->
                      to_elicitation_field key property
                        (List.mem key required))
                    properties;
              }
          in
          (match state with
          | Not_answered -> Json.Object [ ("action", Json.String "cancel") ]
          | Answered answer ->
              Json.Object
                [ ("action", Json.String "accept"); ("content", Json.Object answer) ]))

(* Why a connect failed, for the pool (client.ts ConnectError
   refusal): Answered = the server answered and refused the
   handshake, Missing = it is not there, Repeats = connecting
   again would fail the same way for now. *)
type connect_refusal = Refusal_answered | Refusal_missing | Refusal_repeats

type connect_error = { message : string; refusal : connect_refusal option }

type rpc_error = { code : int option; message : string }

type pending = {
  mutable outcome : (Json.t, rpc_error) result option;
  wake : Unix.file_descr;
}

(* ---------- MCP extensions (client.ts) ---------- *)

let events_extension = "io.modelcontextprotocol/events"
let skills_extension = "io.modelcontextprotocol/skills"
let app_extension = "io.modelcontextprotocol/ui"
let app_mime = "text/html;profile=mcp-app"
let subscription_id_key = "io.modelcontextprotocol/subscriptionId"
let header_mismatch_code = -32020

type event_type = {
  name : string;
  description : string option;
  delivery : string list;
  input_schema : Json.t;
  payload_schema : Json.t;
}

type event_error = { code : int; message : string; data : Json.t option }

type event_message =
  | Event_active of { cursor : string option; truncated : bool }
  | Event_event of {
      event_id : string;
      name : string;
      timestamp : string;
      data : Json.t;
      cursor : string option;
    }
  | Event_heartbeat of { cursor : string option }
  | Event_error_message of event_error

type event_stream_error =
  | Event_rejected of { code : int; message : string }
  | Event_terminated of event_error
  | Event_failed of string

let event_stream_error_to_string = function
  | Event_rejected { message; _ } -> message
  | Event_terminated { message; _ } -> message
  | Event_failed message -> message

type header_param = { path : string list; header : string }

type known_event = {
  event_type : event_type;
  headers : header_param list;
  arguments_match : Json.t -> bool;
  data_match : Json.t -> bool;
}

(* One open events/stream: notifications routed by subscription id
   queue here; the blocking reader drains them and watches the
   heartbeat silence deadline. *)
type event_stream = {
  stream_name : string;
  queue : event_message Queue.t;
  queue_mutex : Mutex.t;
  wake_r : Unix.file_descr;
  wake_w : Unix.file_descr;
  mutable silence_ms : int;
  mutable last_heard : float;
  mutable terminated : event_error option;
}

let create_event_stream name =
  let wake_r, wake_w = Unix.pipe ~cloexec:true () in
  {
    stream_name = name;
    queue = Queue.create ();
    queue_mutex = Mutex.create ();
    wake_r;
    wake_w;
    silence_ms = 90_000;
    last_heard = Unix.gettimeofday ();
    terminated = None;
  }

let poke_event_stream stream =
  try ignore (Unix.write stream.wake_w (Bytes.of_string "x") 0 1) with _ -> ()

let deliver_event stream message =
  Mutex.lock stream.queue_mutex;
  Queue.add message stream.queue;
  stream.last_heard <- Unix.gettimeofday ();
  Mutex.unlock stream.queue_mutex;
  poke_event_stream stream


type client = {
  name : string;
  directory : string;
  version : string;
  roots : bool;
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  stderr : Unix.file_descr;
  mutable stderr_tail : string;
  mutable next_id : int;
  mutable progress_counter : int;
  mutable protocol_version : string option;
  mutable modern : bool;
  mutable instructions : string option;
  mutable server_info : Json.t option;
  mutable capabilities : Json.t option;
  mutable client_capabilities : Json.t;
  mutable closed : bool;
  mutable elicitation : elicitation_handler option;
  mutable on_tools_changed : (unit -> unit) option;
  mutable on_prompts_changed : (unit -> unit) option;
  mutable on_resources_changed : (unit -> unit) option;
  mutable on_close : (string -> unit) option;
  mutable declare_events : bool;
  mutable declare_skills : bool;
  mutable declare_apps : bool;
  mutable event_types : (string, known_event) Hashtbl.t;
  event_streams : (int, event_stream) Hashtbl.t;
  mutable listed_tools : tool list;
  pending : (int, pending) Hashtbl.t;
  mutex : Mutex.t;
  write_mutex : Mutex.t;
  mutable reader_started : bool;
  mutable listen_id : int option;
  mutable listen_kinds : string list;
  mutable listen_backoff_ms : int;
  mutable listen_generation : int;
}

let modern_protocol_version = "2026-07-28"
let probe_timeout_ms = 5_000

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
  else begin
    Mutex.lock client.write_mutex;
    let result =
      try
        write_all client.stdin (Json.to_string value ^ "\n");
        Ok ()
      with Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
    in
    Mutex.unlock client.write_mutex;
    result
  end

let exited_message client =
  drain_stderr client;
  let code =
    if client.pid <= 0 then None
    else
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

let file_uri path =
  let path =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path
  in
  "file://" ^ path

let reply_json client id result =
  ignore
    (send_json client
       (Json.Object
          [ ("jsonrpc", Json.String "2.0"); ("id", id); ("result", result) ]))

let reply_error client id code message =
  ignore
    (send_json client
       (Json.Object
          [
            ("jsonrpc", Json.String "2.0");
            ("id", id);
            ( "error",
              Json.Object
                [
                  ("code", Json.Number (string_of_int code));
                  ("message", Json.String message);
                ] );
          ]))

let roots_result client =
  Json.Object
    [
      ( "roots",
        Json.Array
          [ Json.Object [ ("uri", Json.String (file_uri client.directory)) ] ] );
    ]

let changed_callback client = function
  | "tools" -> client.on_tools_changed
  | "prompts" -> client.on_prompts_changed
  | "resources" -> client.on_resources_changed
  | _ -> None

(* Reopen a listen stream the server ended or dropped: backoff
   growing from a second to about 30 seconds, jittered, then
   relist every subscribed kind to catch changes missed while it
   was closed (client.ts + event-stream.ts reopen). A refusal
   (JSON-RPC error) is not retried. *)
let rec schedule_listen_reopen client generation =
  let backoff = client.listen_backoff_ms in
  client.listen_backoff_ms <- min 30_000 (backoff * 2);
  let jitter = 0.8 +. Random.float 0.4 in
  ignore
    (Thread.create
       (fun () ->
         Thread.delay (float_of_int backoff *. jitter /. 1000.0);
         if (not client.closed) && client.listen_generation = generation then begin
           List.iter
             (fun kind ->
               Option.iter (fun callback -> callback ())
                 (changed_callback client kind))
             client.listen_kinds;
           open_listen client
         end)
       ())

and open_listen client =
  if (not client.closed) && client.listen_kinds <> [] then begin
    let id = client.next_id in
    client.next_id <- id + 1;
    client.listen_id <- Some id;
    let notifications =
      Json.Object
        (List.map
           (fun kind -> (kind ^ "ListChanged", Json.Bool true))
           client.listen_kinds)
    in
    ignore
      (send_json client
         (Json.Object
            [
              ("jsonrpc", Json.String "2.0");
              ("id", Json.Number (string_of_int id));
              ("method", Json.String "subscriptions/listen");
              ( "params",
                with_envelope client
                  (Json.Object [ ("notifications", notifications) ]) );
            ]))
  end

(* The 2026-07-28 protocol envelope every modern request carries
   in params._meta (client.ts: the SDK adds it; discover reads
   clientCapabilities from it). Existing _meta entries (session
   id, progress token) are kept. *)
and with_envelope client params =
  let fields = match params with Json.Object fields -> fields | _ -> [] in
  let existing =
    match List.assoc_opt "_meta" fields with
    | Some (Json.Object meta) -> meta
    | _ -> []
  in
  let envelope =
    [
      ( "io.modelcontextprotocol/protocolVersion",
        Json.String modern_protocol_version );
      ( "io.modelcontextprotocol/clientInfo",
        Json.Object
          [
            ("name", Json.String "opencode");
            ("version", Json.String client.version);
          ] );
      ("io.modelcontextprotocol/clientCapabilities", client.client_capabilities);
    ]
  in
  Json.Object
    (List.filter (fun (key, _) -> key <> "_meta") fields
    @ [ ("_meta", Json.Object (envelope @ existing)) ])

(* ---------- x-mcp-header mirroring (SEP-2243, client.ts) ---------- *)

let base64_encode text =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let length = String.length text in
  let buf = Buffer.create ((length + 2) / 3 * 4) in
  let rec loop i =
    if i < length then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < length then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < length then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < length then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf (if i + 2 < length then alphabet.[c land 63] else '=');
      loop (i + 3)
    end
  in
  loop 0;
  Buffer.contents buf

let base64_decode text =
  let value = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | _ -> -1
  in
  let length = String.length text in
  if length mod 4 <> 0 then None
  else
    let buf = Buffer.create (length / 4 * 3) in
    let rec loop i =
      if i >= length then Some (Buffer.contents buf)
      else
        let quad = String.sub text i 4 in
        let padding =
          if quad.[3] = '=' then if quad.[2] = '=' then 2 else 1 else 0
        in
        let values =
          List.map
            (fun c -> if c = '=' then 0 else value c)
            [ quad.[0]; quad.[1]; quad.[2]; quad.[3] ]
        in
        if List.exists (fun v -> v < 0) values then None
        else begin
          let n =
            List.fold_left (fun acc v -> (acc lsl 6) lor v) 0 values
          in
          Buffer.add_char buf (Char.chr ((n lsr 16) land 255));
          if padding < 2 then Buffer.add_char buf (Char.chr ((n lsr 8) land 255));
          if padding < 1 then Buffer.add_char buf (Char.chr (n land 255));
          loop (i + 4)
        end
    in
    loop 0

let header_token text =
  text <> ""
  && String.for_all
       (fun c ->
         (c >= 'a' && c <= 'z')
         || (c >= 'A' && c <= 'Z')
         || (c >= '0' && c <= '9')
         || String.contains "!#$%&'*+-.^_`|~" c)
       text

let unreachable_keys =
  [
    "items"; "prefixItems"; "contains"; "additionalProperties";
    "unevaluatedProperties"; "unevaluatedItems"; "propertyNames";
    "patternProperties"; "dependentSchemas"; "oneOf"; "anyOf"; "allOf";
    "not"; "if"; "then"; "else"; "$defs"; "definitions";
  ]

(* The annotated arguments of an input schema, or why its
   annotations are invalid (client.ts headerParams). *)
let header_params schema =
  let params = ref [] in
  let seen = Hashtbl.create 8 in
  let rec visit node path reachable =
    match node with
    | Json.Array items ->
        List.find_map (fun child -> visit child path false) items
    | Json.Object fields -> (
        let fault =
          match List.assoc_opt "x-mcp-header" fields with
          | None -> None
          | Some header ->
              let at =
                match path with [] -> "<root>" | _ -> String.concat "." path
              in
              if (not reachable) || path = [] then
                Some
                  (at
                 ^ ": x-mcp-header is only allowed on a property reached \
                    through properties")
              else
                match header with
                | Json.String header when header_token header -> (
                    match List.assoc_opt "type" fields with
                    | Some (Json.String ("string" | "integer" | "boolean")) ->
                        if Hashtbl.mem seen (String.lowercase_ascii header)
                        then
                          Some
                            (Printf.sprintf "%s: x-mcp-header %s is declared twice"
                               at header)
                        else begin
                          Hashtbl.replace seen
                            (String.lowercase_ascii header) ();
                          params := { path; header } :: !params;
                          None
                        end
                    | _ ->
                        Some
                          (at
                         ^ ": x-mcp-header needs a string, integer or boolean \
                            type"))
                | _ -> Some (at ^ ": x-mcp-header is not a valid header name")
        in
        match fault with
        | Some _ as fault -> fault
        | None -> (
            let from_properties =
              match List.assoc_opt "properties" fields with
              | Some (Json.Object properties) ->
                  List.find_map
                    (fun (key, child) -> visit child (path @ [ key ]) reachable)
                    properties
              | _ -> None
            in
            match from_properties with
            | Some _ as fault -> fault
            | None ->
                List.find_map
                  (fun (key, child) ->
                    if not (List.mem key unreachable_keys) then None
                    else
                      let child =
                        match child with
                        | Json.Object entries
                          when List.mem key
                                 [
                                   "patternProperties"; "dependentSchemas";
                                   "$defs"; "definitions";
                                 ] ->
                            Json.Array (List.map snd entries)
                        | other -> other
                      in
                      visit child path false)
                  fields))
    | _ -> None
  in
  match visit schema [] true with
  | Some fault -> Error fault
  | None -> Ok (List.rev !params)

(* Mcp-Param-* headers for the annotated arguments that hold a
   primitive value (client.ts paramHeaders). *)
let param_headers params arguments =
  List.filter_map
    (fun param ->
      let value =
        List.fold_left
          (fun node key ->
            match node with
            | Some (Json.Object fields) -> List.assoc_opt key fields
            | _ -> None)
          (Some arguments) param.path
      in
      let text =
        match value with
        | Some (Json.String text) -> Some text
        | Some (Json.Bool flag) -> Some (string_of_bool flag)
        | Some (Json.Number raw) -> (
            match float_of_string_opt raw with
            | Some number
              when Float.is_finite number
                   && (not (Float.is_integer number)
                      || Float.abs number <= 9007199254740991.0) ->
                Some
                  (if Float.is_integer number then
                     Printf.sprintf "%.0f" number
                   else raw)
            | _ -> None)
        | _ -> None
      in
      match text with
      | None -> None
      | Some text ->
          let plain =
            text <> "" && text = String.trim text
            && String.for_all
                 (fun c -> c = '\t' || (c >= ' ' && c <= '~'))
                 text
            && not
                 (String.length text >= 11
                 && String.sub text 0 9 = "=?base64?"
                 && String.sub text (String.length text - 2) 2 = "?=")
          in
          Some
            ( "Mcp-Param-" ^ param.header,
              if plain then text
              else "=?base64?" ^ base64_encode text ^ "?=" ))
    params

(* Fails closed: a schema that can't be checked gives None.
   Never coerces or strips fields; excess properties are an
   error (client.ts matcher over codecFor). *)
let matcher schema =
  let uncheckable =
    let rec scan = function
      | Json.Object fields ->
          List.mem_assoc "$ref" fields
          || List.exists (fun (_, value) -> scan value) fields
      | Json.Array items -> List.exists scan items
      | _ -> false
    in
    scan schema
  in
  if uncheckable then None
  else
    let rec check schema value =
      match schema with
      | Json.Bool flag -> flag
      | Json.Object fields -> (
          let type_ok =
            match List.assoc_opt "type" fields with
            | None -> true
            | Some (Json.String "object") -> (
                match value with Json.Object _ -> true | _ -> false)
            | Some (Json.String "array") -> (
                match value with Json.Array _ -> true | _ -> false)
            | Some (Json.String "string") -> (
                match value with Json.String _ -> true | _ -> false)
            | Some (Json.String "boolean") -> (
                match value with Json.Bool _ -> true | _ -> false)
            | Some (Json.String "null") -> value = Json.Null
            | Some (Json.String "integer") -> (
                match value with
                | Json.Number raw -> (
                    match float_of_string_opt raw with
                    | Some number -> Float.is_integer number
                    | None -> false)
                | _ -> false)
            | Some (Json.String "number") -> (
                match value with Json.Number _ -> true | _ -> false)
            | Some (Json.Array types) ->
                List.exists
                  (fun ty ->
                    check (Json.Object [ ("type", ty) ]) value)
                  types
            | Some _ -> false
          in
          if not type_ok then false
          else
            let enum_ok =
              match List.assoc_opt "enum" fields with
              | Some (Json.Array options) -> List.mem value options
              | _ -> true
            in
            let const_ok =
              match List.assoc_opt "const" fields with
              | Some expected -> value = expected
              | None -> true
            in
            let combinators_ok =
              (match List.assoc_opt "allOf" fields with
               | Some (Json.Array schemas) ->
                   List.for_all (fun schema -> check schema value) schemas
               | _ -> true)
              && (match List.assoc_opt "anyOf" fields with
                  | Some (Json.Array schemas) ->
                      List.exists (fun schema -> check schema value) schemas
                  | _ -> true)
              && (match List.assoc_opt "oneOf" fields with
                  | Some (Json.Array schemas) ->
                      List.length
                        (List.filter (fun schema -> check schema value) schemas)
                      = 1
                  | _ -> true)
              && (match List.assoc_opt "not" fields with
                  | Some schema -> not (check schema value)
                  | None -> true)
            in
            let object_ok =
              match value with
              | Json.Object entries ->
                  let properties =
                    match List.assoc_opt "properties" fields with
                    | Some (Json.Object properties) -> properties
                    | _ -> []
                  in
                  let required =
                    match List.assoc_opt "required" fields with
                    | Some (Json.Array items) ->
                        List.filter_map
                          (function Json.String key -> Some key | _ -> None)
                          items
                    | _ -> []
                  in
                  List.for_all (fun key -> List.mem_assoc key entries) required
                  && List.for_all
                       (fun (key, entry) ->
                         match List.assoc_opt key properties with
                         | Some property_schema -> check property_schema entry
                         | None ->
                             (* Excess properties are an error when the
                                schema names its properties. *)
                             properties = []
                             ||
                             match List.assoc_opt "additionalProperties" fields with
                             | Some (Json.Bool true) -> true
                             | Some (Json.Object _ as extra) -> check extra entry
                             | _ -> false)
                       entries
              | _ -> true
            in
            let array_ok =
              match (value, List.assoc_opt "items" fields) with
              | Json.Array items, Some item_schema ->
                  List.for_all (check item_schema) items
              | _ -> true
            in
            enum_ok && const_ok && combinators_ok && object_ok && array_ok)
      | _ -> true
    in
    Some (check schema)

(* ---------- MCP Events decoding (client.ts) ---------- *)

let decode_event_type value =
  match value with
  | Json.Object fields -> (
      match
        ( string_field fields "name",
          List.assoc_opt "delivery" fields,
          List.assoc_opt "inputSchema" fields,
          List.assoc_opt "payloadSchema" fields )
      with
      | Some name, Some (Json.Array delivery), Some (Json.Object _ as input),
        Some (Json.Object _ as payload)
        when delivery <> []
             && List.for_all
                  (function Json.String _ -> true | _ -> false)
                  delivery ->
          Some
            {
              name;
              description = string_field fields "description";
              delivery =
                List.filter_map
                  (function Json.String text -> Some text | _ -> None)
                  delivery;
              input_schema = input;
              payload_schema = payload;
            }
      | _ -> None)
  | _ -> None

let known_event_of event_type =
  match header_params event_type.input_schema with
  | Error _ -> None
  | Ok headers -> (
      match
        (matcher event_type.input_schema, matcher event_type.payload_schema)
      with
      | Some arguments_match, Some data_match ->
          Some { event_type; headers; arguments_match; data_match }
      | _ -> None)

let cursor_of fields =
  match List.assoc_opt "cursor" fields with
  | Some (Json.String cursor) -> Some (Some cursor)
  | Some Json.Null | None -> Some None
  | Some _ -> None

let subscription_of fields =
  match List.assoc_opt "_meta" fields with
  | Some (Json.Object meta) -> (
      match List.assoc_opt subscription_id_key meta with
      | Some (Json.String id) -> Some id
      | Some (Json.Number raw) -> (
          match Json.as_int (Json.Number raw) with
          | Some id -> Some (string_of_int id)
          | None -> None)
      | _ -> None)
  | _ -> None

let iso8601 text =
  let length = String.length text in
  length >= 20
  && text.[4] = '-' && text.[7] = '-' && text.[10] = 'T' && text.[13] = ':'
  &&
  let digits from count =
    let rec loop i =
      i >= from + count
      || (text.[i] >= '0' && text.[i] <= '9' && loop (i + 1))
    in
    from + count <= length && loop from
  in
  digits 0 4 && digits 5 2 && digits 8 2 && digits 11 2 && digits 14 2
  &&
  let month = int_of_string (String.sub text 5 2) in
  let day = int_of_string (String.sub text 8 2) in
  let hour = int_of_string (String.sub text 11 2) in
  month >= 1 && month <= 12 && day >= 1 && day <= 31 && hour <= 23

(* One notifications/events/* message: its subscription id and the
   decoded message, or a termination. Malformed notifications
   decode to None and are dropped, as the SDK schema check does. *)
let decode_event_notification method_name params =
  match params with
  | Json.Object fields -> (
      match subscription_of fields with
      | None -> None
      | Some subscription -> (
          let error_of () =
            match List.assoc_opt "error" fields with
            | Some (Json.Object error) -> (
                match
                  ( Option.bind (List.assoc_opt "code" error) Json.as_int,
                    string_field error "message" )
                with
                | Some code, Some message ->
                    Some
                      {
                        code;
                        message;
                        data = List.assoc_opt "data" error;
                      }
                | _ -> None)
            | _ -> None
          in
          match method_name with
          | "notifications/events/active" -> (
              match
                ( cursor_of fields,
                  Option.bind (List.assoc_opt "heartbeatMs" fields) Json.as_int
                )
              with
              | Some cursor, Some heartbeat when heartbeat > 0 ->
                  Some
                    ( subscription,
                      `Message
                        ( Event_active
                            {
                              cursor;
                              truncated =
                                bool_field fields "truncated"
                                |> Option.value ~default:false;
                            },
                          Some heartbeat ) )
              | _ -> None)
          | "notifications/events/event" -> (
              match
                ( string_field fields "eventId",
                  string_field fields "name",
                  string_field fields "timestamp",
                  List.assoc_opt "data" fields,
                  cursor_of fields )
              with
              | Some event_id, Some name, Some timestamp,
                Some (Json.Object _ as data), Some cursor
                when iso8601 timestamp ->
                  Some
                    ( subscription,
                      `Message
                        ( Event_event
                            { event_id; name; timestamp; data; cursor },
                          None ) )
              | _ -> None)
          | "notifications/events/heartbeat" -> (
              match cursor_of fields with
              | Some cursor ->
                  Some
                    ( subscription,
                      `Message (Event_heartbeat { cursor }, None) )
              | None -> None)
          | "notifications/events/error" -> (
              match error_of () with
              | Some error ->
                  Some
                    (subscription, `Message (Event_error_message error, None))
              | None -> None)
          | "notifications/events/terminated" -> (
              match error_of () with
              | Some error -> Some (subscription, `Terminated error)
              | None -> None)
          | _ -> None))
  | _ -> None

(* ---------- MCP Apps view (tool/mcp.ts appView) ---------- *)

type app_view = { resource_uri : string option; visibility : string list }

let app_view (tool : tool) =
  let meta =
    match tool.meta with Some (Json.Object fields) -> fields | _ -> []
  in
  let ui =
    match List.assoc_opt "ui" meta with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let uri =
    match string_field ui "resourceUri" with
    | Some _ as uri -> uri
    | None -> string_field meta "ui/resourceUri"
  in
  {
    resource_uri =
      (match uri with
       | Some uri
         when String.length uri >= 5 && String.sub uri 0 5 = "ui://" ->
           Some uri
       | _ -> None);
    visibility =
      (match List.assoc_opt "visibility" ui with
       | Some (Json.Array items) ->
           List.filter_map
             (function Json.String text -> Some text | _ -> None)
             items
       | _ -> [ "model"; "app" ]);
  }

(* ---------- MCP Skills (SEP-2640, client.ts Skills) ---------- *)

type skill_file_entry = { uri : string; digest : string; size : int }

type skill = {
  uri : string;
  frontmatter : Json.t;
  resources : [ `Dynamic | `Files of skill_file_entry list ];
  raw : Json.t;
}

type skill_file = { uri : string; text : string option; blob : string option }

type skill_mismatch = {
  uri : string;
  check : [ `Unlisted | `Size | `Digest | `Frontmatter ];
  message : string;
}

let decode_skill value =
  match value with
  | Json.Object fields -> (
      match
        ( string_field fields "uri",
          List.assoc_opt "frontmatter" fields,
          List.assoc_opt "resources" fields )
      with
      | Some uri, Some (Json.Object frontmatter as frontmatter_json), resources
        when string_field frontmatter "name" <> None
             && string_field frontmatter "description" <> None -> (
          match resources with
          | Some (Json.String "dynamic") ->
              Some
                {
                  uri;
                  frontmatter = frontmatter_json;
                  resources = `Dynamic;
                  raw = value;
                }
          | Some (Json.Array items) ->
              let files =
                List.filter_map
                  (function
                    | Json.Object file -> (
                        match
                          ( string_field file "uri",
                            string_field file "digest",
                            Option.bind (List.assoc_opt "size" file) Json.as_int
                          )
                        with
                        | Some uri, Some digest, Some size ->
                            Some { uri; digest; size }
                        | _ -> None)
                    | _ -> None)
                  items
              in
              if List.length files = List.length items then
                Some
                  {
                    uri;
                    frontmatter = frontmatter_json;
                    resources = `Files files;
                    raw = value;
                  }
              else None
          | _ -> None)
      | _ -> None)
  | _ -> None

(* Saved entries that still match the skill entry schema. *)
let decode_skills entries = List.filter_map decode_skill entries

let skill_name (skill : skill) =
  match skill.frontmatter with
  | Json.Object fields -> string_field fields "name"
  | _ -> None

(* The file a read asks for: SKILL.md by default, else the listed
   file whose path below the skill folder is [ref]. *)
let skill_file_uri (skill : skill) ref =
  match ref with
  | None -> skill.uri
  | Some ref ->
      let folder =
        match String.rindex_opt skill.uri '/' with
        | Some index -> String.sub skill.uri 0 (index + 1)
        | None -> skill.uri ^ "/"
      in
      folder ^ ref

(* Verify a read file against its entry: listed, size, digest,
   and for SKILL.md the frontmatter name/description. *)
let verify_skill_file (skill : skill) ~uri content =
  let bytes =
    match content with
    | { text = Some text; _ } -> text
    | { blob = Some blob; _ } -> (
        match base64_decode blob with Some bytes -> bytes | None -> blob)
    | _ -> ""
  in
  match skill.resources with
  | `Dynamic -> Ok content
  | `Files files -> (
      match List.find_opt (fun (file : skill_file_entry) -> file.uri = uri) files with
      | None ->
          Error
            {
              uri;
              check = `Unlisted;
              message =
                Printf.sprintf "MCP skill file %s is not listed in %s" uri
                  skill.uri;
            }
      | Some entry ->
          if String.length bytes <> entry.size then
            Error
              {
                uri;
                check = `Size;
                message =
                  Printf.sprintf
                    "MCP skill file %s is %d bytes, listed as %d" uri
                    (String.length bytes) entry.size;
              }
          else
            let digest =
              "sha256:" ^ Provider_bedrock.sha256_hex bytes
            in
            if digest <> entry.digest then
              Error
                {
                  uri;
                  check = `Digest;
                  message =
                    Printf.sprintf
                      "MCP skill file %s digest %s does not match listed %s"
                      uri digest entry.digest;
                }
            else if uri = skill.uri then
              (* Frontmatter of SKILL.md must match the entry. *)
              let field key =
                let prefix = key ^ ":" in
                bytes |> String.split_on_char '\n'
                |> List.find_map (fun line ->
                       let line = String.trim line in
                       if
                         String.length line > String.length prefix
                         && String.sub line 0 (String.length prefix) = prefix
                       then
                         Some
                           (String.trim
                              (String.sub line (String.length prefix)
                                 (String.length line - String.length prefix)))
                       else None)
              in
              let listed key =
                match skill.frontmatter with
                | Json.Object fields -> string_field fields key
                | _ -> None
              in
              if field "name" = listed "name"
                 && field "description" = listed "description"
              then Ok content
              else
                Error
                  {
                    uri;
                    check = `Frontmatter;
                    message =
                      Printf.sprintf
                        "MCP skill file %s frontmatter does not match its \
                         entry"
                        uri;
                  }
            else Ok content)



let events_relist_hook : (client -> unit) ref = ref (fun _ -> ())

(* Answer server-initiated requests the way client.ts does:
   roots/list returns the workspace directory (a shared
   connection declares no roots and leaves it unanswered),
   elicitation/create goes to the elicitation handler on its own
   thread so the reader keeps dispatching (a legacy URL
   completion can settle the form), ping answers empty; anything
   else is method-not-found. List-changed, subscriptions
   acknowledged and elicitation-complete notifications reach
   their callbacks; the rest are dropped. *)
let handle_server_message client message =
  match message with
  | Json.Object fields -> (
      match (List.assoc_opt "id" fields, List.assoc_opt "method" fields) with
      | Some id, Some (Json.String "roots/list") ->
          if client.roots then reply_json client id (roots_result client)
          else reply_error client id (-32601) "Method not found: roots/list"
      | Some id, Some (Json.String "ping") ->
          reply_json client id (Json.Object [])
      | Some id, Some (Json.String "elicitation/create") -> (
          match client.elicitation with
          | Some handler ->
              let params =
                Option.value ~default:(Json.Object [])
                  (List.assoc_opt "params" fields)
              in
              ignore
                (Thread.create
                   (fun () ->
                     try
                       reply_json client id
                         (handle_elicitation ~server:client.name handler params)
                     with exn ->
                       reply_error client id (-32603) (Printexc.to_string exn))
                   ())
          | None ->
              reply_error client id (-32601)
                "Method not found: elicitation/create")
      | Some id, Some (Json.String method_name) ->
          reply_error client id (-32601) ("Method not found: " ^ method_name)
      | None, Some (Json.String "notifications/elicitation/complete") -> (
          match (client.elicitation, List.assoc_opt "params" fields) with
          | Some handler, Some (Json.Object params) -> (
              match string_field params "elicitationId" with
              | Some elicitation_id ->
                  handler.complete ~server:client.name ~elicitation_id
              | None -> ())
          | _ -> ())
      | None, Some (Json.String "notifications/subscriptions/acknowledged") ->
          client.listen_backoff_ms <- 1_000
      | None, Some (Json.String "notifications/tools/list_changed") ->
          (* Off the reader thread: the callback relists, which
             needs the reader to dispatch the list response. *)
          Option.iter
            (fun callback -> ignore (Thread.create callback ()))
            client.on_tools_changed
      | None, Some (Json.String "notifications/prompts/list_changed") ->
          (* Off the reader thread: the callback relists, which
             needs the reader to dispatch the list response. *)
          Option.iter
            (fun callback -> ignore (Thread.create callback ()))
            client.on_prompts_changed
      | None, Some (Json.String "notifications/resources/list_changed") ->
          (* Off the reader thread: the callback relists, which
             needs the reader to dispatch the list response. *)
          Option.iter
            (fun callback -> ignore (Thread.create callback ()))
            client.on_resources_changed;
          (* MCP Skills announces a changed list as a resource
             list change; the wiring refreshes skills there. *)
          ()
      | None, Some (Json.String "notifications/events/list_changed") ->
          ignore
            (Thread.create
               (fun () ->
                 if client.declare_events && client.modern then
                   !events_relist_hook client)
               ())
      | None, Some (Json.String method_name)
        when String.length method_name > 21
             && String.sub method_name 0 21 = "notifications/events/" -> (
          match
            decode_event_notification method_name
              (Option.value ~default:(Json.Object [])
                 (List.assoc_opt "params" fields))
          with
          | Some (subscription, `Message (message, heartbeat)) -> (
              match int_of_string_opt subscription with
              | Some id -> (
                  match Hashtbl.find_opt client.event_streams id with
                  | Some stream ->
                      (match heartbeat with
                       | Some heartbeat ->
                           stream.silence_ms <- heartbeat * 3
                       | None -> ());
                      deliver_event stream message
                  | None -> ())
              | None -> ())
          | Some (subscription, `Terminated error) -> (
              match int_of_string_opt subscription with
              | Some id -> (
                  match Hashtbl.find_opt client.event_streams id with
                  | Some stream ->
                      stream.terminated <- Some error;
                      stream.last_heard <- Unix.gettimeofday ();
                      poke_event_stream stream
                  | None -> ())
              | None -> ())
          | None -> ())
      | _ -> ())
  | _ -> ()

let settle_pending client id outcome =
  Mutex.lock client.mutex;
  let entry = Hashtbl.find_opt client.pending id in
  (match entry with
   | Some entry ->
       Hashtbl.remove client.pending id;
       entry.outcome <- Some outcome
   | None -> ());
  Mutex.unlock client.mutex;
  match entry with
  | Some entry -> (try ignore (Unix.write entry.wake (Bytes.of_string "x") 0 1) with _ -> ())
  | None -> ()

let fail_all_pending client message =
  Mutex.lock client.mutex;
  let entries =
    Hashtbl.fold (fun id entry acc -> (id, entry) :: acc) client.pending []
  in
  Hashtbl.clear client.pending;
  Mutex.unlock client.mutex;
  List.iter
    (fun (_, entry) ->
      entry.outcome <- Some (Error { code = None; message });
      try ignore (Unix.write entry.wake (Bytes.of_string "x") 0 1) with _ -> ())
    entries

(* One reader thread owns stdout: responses settle their pending
   request, server requests and notifications dispatch as they
   arrive, so elicitation and list-changed work while a tool call
   is in flight. EOF fails everything pending. *)
let start_reader client =
  if not client.reader_started then begin
    client.reader_started <- true;
    ignore
      (Thread.create
         (fun () ->
           let buffer = ref "" in
           let chunk = Bytes.create 65536 in
           let dispatch line =
             let line =
               if String.length line > 0 && line.[String.length line - 1] = '\r'
               then String.sub line 0 (String.length line - 1)
               else line
             in
             if String.trim line <> "" then
               match Json.parse line with
               | Error _ -> ()
               | Ok (Json.Object fields as message) -> (
                   match
                     (List.assoc_opt "id" fields, List.assoc_opt "method" fields)
                   with
                   | Some (Json.Number raw), None -> (
                       match int_of_string_opt raw with
                       | Some id when client.listen_id = Some id ->
                           client.listen_id <- None;
                           (* A JSON-RPC error is a refusal: not retried.
                              A result means the server closed the
                              stream: reopen with backoff. *)
                           if List.mem_assoc "error" fields then
                             client.listen_kinds <- []
                           else if not client.closed then
                             schedule_listen_reopen client
                               client.listen_generation
                       | Some id ->
                           let outcome =
                             match List.assoc_opt "error" fields with
                             | Some (Json.Object error) ->
                                 Error
                                   {
                                     code =
                                       (match List.assoc_opt "code" error with
                                        | Some value -> Json.as_int value
                                        | None -> None);
                                     message =
                                       (match string_field error "message" with
                                        | Some text -> text
                                        | None ->
                                            Json.to_string (Json.Object error));
                                   }
                             | _ ->
                                 Ok
                                   (Option.value ~default:Json.Null
                                      (List.assoc_opt "result" fields))
                           in
                           settle_pending client id outcome
                       | None -> ())
                   | _ -> handle_server_message client message)
               | Ok _ -> ()
           in
           let rec loop () =
             match Unix.read client.stdout chunk 0 (Bytes.length chunk) with
             | 0 -> ()
             | count ->
                 buffer := !buffer ^ Bytes.sub_string chunk 0 count;
                 let rec lines () =
                   match String.index_opt !buffer '\n' with
                   | Some index ->
                       let line = String.sub !buffer 0 index in
                       buffer :=
                         String.sub !buffer (index + 1)
                           (String.length !buffer - index - 1);
                       dispatch line;
                       lines ()
                   | None ->
                       if String.length !buffer > max_frame_bytes then
                         fail_all_pending client
                           (Printf.sprintf
                              "MCP server %s wrote more than 16 MiB to \
                               stdout without a message boundary"
                              client.name)
                 in
                 lines ();
                 if not client.closed then loop ()
             | exception _ -> ()
           in
           loop ();
           if not client.closed then begin
             let message = exited_message client in
             fail_all_pending client message;
             Option.iter (fun callback -> callback message) client.on_close
           end)
         ())
  end

let request_ex client ~timeout_ms method_name params =
  let id = client.next_id in
  client.next_id <- id + 1;
  let params =
    if client.modern || method_name = "server/discover" then
      with_envelope client params
    else params
  in
  let wake_r, wake_w = Unix.pipe ~cloexec:true () in
  let entry = { outcome = None; wake = wake_w } in
  Mutex.lock client.mutex;
  Hashtbl.replace client.pending id entry;
  Mutex.unlock client.mutex;
  let message =
    Json.Object
      [
        ("method", Json.String method_name);
        ("params", params);
        ("jsonrpc", Json.String "2.0");
        ("id", Json.Number (string_of_int id));
      ]
  in
  match send_json client message with
  | Error message ->
      Mutex.lock client.mutex;
      Hashtbl.remove client.pending id;
      Mutex.unlock client.mutex;
      (try Unix.close wake_r with _ -> ());
      (try Unix.close wake_w with _ -> ());
      Error { code = None; message }
  | Ok () ->
      let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.0) in
      let rec await () =
        match entry.outcome with
        | Some outcome -> outcome
        | None ->
            let remaining = deadline -. Unix.gettimeofday () in
            if remaining <= 0.0 then begin
              Mutex.lock client.mutex;
              Hashtbl.remove client.pending id;
              Mutex.unlock client.mutex;
              ignore
                (send_json client
                   (Json.Object
                      [
                        ("jsonrpc", Json.String "2.0");
                        ("method", Json.String "notifications/cancelled");
                        ( "params",
                          Json.Object
                            [
                              ("requestId", Json.Number (string_of_int id));
                              ("reason", Json.String "timed out");
                            ] );
                      ]));
              Error
                {
                  code = None;
                  message =
                    Printf.sprintf "MCP request %s timed out after %dms"
                      method_name timeout_ms;
                }
            end
            else begin
              (match Unix.select [ wake_r ] [] [] remaining with
               | _ -> ());
              await ()
            end
      in
      let outcome = await () in
      (try Unix.close wake_r with _ -> ());
      (try Unix.close wake_w with _ -> ());
      outcome

let request client ~timeout_ms method_name params =
  Result.map_error
    (fun (error : rpc_error) -> error.message)
    (request_ex client ~timeout_ms method_name params)

(* A modern request that can come back asking for input (tool
   calls, prompts, resource reads): an input_required result
   carries inputRequests the client answers — elicitation through
   the per-request handler when one is brought, else the
   connection's; roots from the workspace directory — and the
   request retries with inputResponses and the requestState. *)
let request_input ?elicitation client ~timeout_ms method_name params =
  let rec attempt params =
    match request client ~timeout_ms method_name params with
    | Error _ as error -> error
    | Ok (Json.Object fields as result) -> (
        match string_field fields "resultType" with
        | Some "input_required" ->
            let requests =
              match List.assoc_opt "inputRequests" fields with
              | Some (Json.Object requests) -> requests
              | _ -> []
            in
            let answer (key, request) =
              match request with
              | Json.Object request_fields -> (
                  let request_params =
                    Option.value ~default:(Json.Object [])
                      (List.assoc_opt "params" request_fields)
                  in
                  match string_field request_fields "method" with
                  | Some "elicitation/create" -> (
                      match
                        match elicitation with
                        | Some _ as handler -> handler
                        | None -> client.elicitation
                      with
                      | Some handler ->
                          Ok
                            ( key,
                              handle_elicitation ~server:client.name handler
                                request_params )
                      | None ->
                          Error "Method not found: elicitation/create")
                  | Some "roots/list" ->
                      if client.roots then Ok (key, roots_result client)
                      else Error "Method not found: roots/list"
                  | Some other -> Error ("Method not found: " ^ other)
                  | None -> Error "Method not found")
              | _ -> Error "Method not found"
            in
            let rec collect acc = function
              | [] -> Ok (List.rev acc)
              | request :: rest -> (
                  match answer request with
                  | Ok response -> collect (response :: acc) rest
                  | Error _ as error -> error)
            in
            (match collect [] requests with
             | Error _ as error -> error
             | Ok responses ->
                 let base =
                   match params with Json.Object fields -> fields | _ -> []
                 in
                 let retry =
                   Json.Object
                     (List.filter
                        (fun (key, _) ->
                          key <> "inputResponses" && key <> "requestState")
                        base
                     @ [ ("inputResponses", Json.Object responses) ]
                     @
                     match List.assoc_opt "requestState" fields with
                     | Some state -> [ ("requestState", state) ]
                     | None -> [])
                 in
                 attempt retry)
        | _ -> Ok result)
    | Ok result -> Ok result
  in
  attempt params

let request_input_ex ?elicitation client ~timeout_ms method_name params =
  let rec attempt params =
    match request_ex client ~timeout_ms method_name params with
    | Error _ as error -> error
    | Ok (Json.Object fields as result) -> (
        match string_field fields "resultType" with
        | Some "input_required" ->
            let requests =
              match List.assoc_opt "inputRequests" fields with
              | Some (Json.Object requests) -> requests
              | _ -> []
            in
            let answer (key, request) =
              match request with
              | Json.Object request_fields -> (
                  let request_params =
                    Option.value ~default:(Json.Object [])
                      (List.assoc_opt "params" request_fields)
                  in
                  match string_field request_fields "method" with
                  | Some "elicitation/create" -> (
                      match
                        match elicitation with
                        | Some _ as handler -> handler
                        | None -> client.elicitation
                      with
                      | Some handler ->
                          Ok
                            ( key,
                              handle_elicitation ~server:client.name handler
                                request_params )
                      | None ->
                          Error { code = Some (-32601); message = "Method not found: elicitation/create" })
                  | Some "roots/list" ->
                      if client.roots then Ok (key, roots_result client)
                      else Error { code = Some (-32601); message = "Method not found: roots/list" }
                  | Some other -> Error { code = Some (-32601); message = "Method not found: " ^ other }
                  | None -> Error { code = Some (-32601); message = "Method not found" })
              | _ -> Error { code = Some (-32601); message = "Method not found" }
            in
            let rec collect acc = function
              | [] -> Ok (List.rev acc)
              | request :: rest -> (
                  match answer request with
                  | Ok response -> collect (response :: acc) rest
                  | Error _ as error -> error)
            in
            (match collect [] requests with
             | Error _ as error -> error
             | Ok responses ->
                 let base =
                   match params with Json.Object fields -> fields | _ -> []
                 in
                 let retry =
                   Json.Object
                     (List.filter
                        (fun (key, _) ->
                          key <> "inputResponses" && key <> "requestState")
                        base
                     @ [ ("inputResponses", Json.Object responses) ]
                     @
                     match List.assoc_opt "requestState" fields with
                     | Some state -> [ ("requestState", state) ]
                     | None -> [])
                 in
                 attempt retry)
        | _ -> Ok result)
    | Ok result -> Ok result
  in
  attempt params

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

let spawn ?(version = "unknown") ?(roots = true) ~directory ~name (local : local) =
  match local.command with
  | [] -> Error "MCP local server command is empty"
  | program :: args ->
      (* ChildProcess.spawn surfaces a missing program as
         NotFound with the joined command, not a 127 exit. *)
      let cwd0 = resolve_cwd directory local.cwd in
      let executable path =
        try Unix.access path [ Unix.X_OK ]; true with _ -> false
      in
      let found =
        if String.contains program '/' then
          executable
            (if Filename.is_relative program then
               Filename.concat cwd0 program
             else program)
        else
          let path_env =
            match
              List.assoc_opt "PATH"
                (Option.value ~default:[] local.environment)
            with
            | Some _ as value -> value
            | None -> Sys.getenv_opt "PATH"
          in
          match path_env with
          | None -> false
          | Some path ->
              List.exists
                (fun dir ->
                  executable
                    (Filename.concat
                       (if dir = "" then cwd0 else dir)
                       program))
                (String.split_on_char ':' path)
      in
      if not found then
        Error
          (Printf.sprintf "NotFound: ChildProcess.spawn (%s%s)"
             (String.concat " " local.command)
             (if args = [] then " " else ""))
      else
      let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
      let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
      let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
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
          let client =
            {
              name;
              directory;
              version;
              roots;
              pid;
              stdin = stdin_write;
              stdout = stdout_read;
              stderr = stderr_read;
              stderr_tail = "";
              next_id = 0;
              progress_counter = 0;
              protocol_version = None;
              modern = false;
              instructions = None;
              server_info = None;
              capabilities = None;
              client_capabilities = Json.Object [];
              closed = false;
              elicitation = None;
              on_tools_changed = None;
              on_prompts_changed = None;
              on_resources_changed = None;
              on_close = None;
              declare_events = true;
              declare_skills = true;
              declare_apps = false;
              event_types = Hashtbl.create 8;
              event_streams = Hashtbl.create 8;
              listed_tools = [];
              pending = Hashtbl.create 16;
              mutex = Mutex.create ();
              write_mutex = Mutex.create ();
              reader_started = false;
              listen_id = None;
              listen_kinds = [];
              listen_backoff_ms = 1_000;
              listen_generation = 0;
            }
          in
          start_reader client;
          Ok client
      | exception Unix.Unix_error (error, _, _) ->
          List.iter
            (fun fd -> try Unix.close fd with _ -> ())
            [ stdin_read; stdin_write; stdout_read; stdout_write; stderr_read; stderr_write ];
          Error (Unix.error_message error))

(* Legacy initialize handshake. The SDK negotiates the newest
   legacy revision the server accepts; we offer 2025-11-25, the
   newest legacy revision named in client.ts. *)
let legacy_protocol_version = "2025-11-25"

(* client.ts capabilities: elicitation form+url when a handler is
   present, roots unless this connection belongs to no directory
   (a shared pooled one), and the declared extensions (Events,
   Skills, Apps) under extensions. *)
let client_capabilities ?(events = true) ?(skills = true) ?(apps = false)
    ~elicitation ~roots () =
  let extensions =
    (if events then [ (events_extension, Json.Object []) ] else [])
    @ (if skills then [ (skills_extension, Json.Object []) ] else [])
    @
    if apps then
      [
        ( app_extension,
          Json.Object [ ("mimeTypes", Json.Array [ Json.String app_mime ]) ] );
      ]
    else []
  in
  Json.Object
    ((if elicitation then
        [
          ( "elicitation",
            Json.Object [ ("form", Json.Object []); ("url", Json.Object []) ] );
        ]
      else [])
    @ (if roots then [ ("roots", Json.Object []) ] else [])
    @
    if extensions = [] then []
    else [ ("extensions", Json.Object extensions) ])

(* Whether the server offers an extension in its capabilities. *)
let extension_offered capabilities id =
  match capabilities with
  | Some (Json.Object fields) -> (
      match List.assoc_opt "extensions" fields with
      | Some (Json.Object extensions) -> List.mem_assoc id extensions
      | _ -> false)
  | _ -> false

let extension_settings capabilities id =
  match capabilities with
  | Some (Json.Object fields) -> (
      match List.assoc_opt "extensions" fields with
      | Some (Json.Object extensions) -> List.assoc_opt id extensions
      | _ -> None)
  | _ -> None

let trimmed = function
  | Some text ->
      let text = String.trim text in
      if text = "" then None else Some text
  | None -> None

let initialize ~timeout_ms client =
  let params =
    Json.Object
      [
        ("protocolVersion", Json.String legacy_protocol_version);
        ("capabilities", client.client_capabilities);
        ( "clientInfo",
          Json.Object
            [
              ("name", Json.String "opencode");
              ("version", Json.String client.version);
            ] );
      ]
  in
  match request_ex client ~timeout_ms "initialize" params with
  | Error error -> Error error
  | Ok result ->
      (match result with
      | Json.Object fields ->
          client.protocol_version <-
            (match List.assoc_opt "protocolVersion" fields with
            | Some (Json.String text) -> Some text
            | _ -> None);
          client.server_info <- List.assoc_opt "serverInfo" fields;
          client.capabilities <- List.assoc_opt "capabilities" fields;
          client.instructions <- trimmed (string_field fields "instructions")
      | _ -> ());
      Result.map_error
        (fun message -> { code = None; message })
        (notify client "notifications/initialized" (Json.Object []))

(* server/discover: the 2026-07-28 handshake. The result names
   the supported versions, capabilities and instructions, and
   carries serverInfo in _meta. *)
let discover ~timeout_ms client =
  match request_ex client ~timeout_ms "server/discover" (Json.Object []) with
  | Error _ as error -> error
  | Ok (Json.Object fields) ->
      let supported =
        match List.assoc_opt "supportedVersions" fields with
        | Some (Json.Array items) ->
            List.filter_map
              (function Json.String text -> Some text | _ -> None)
              items
        | _ -> []
      in
      if not (List.mem modern_protocol_version supported) then
        Error
          {
            code = None;
            message =
              Printf.sprintf
                "Unsupported protocol version: %s; the server supports %s. \
                 Set \"protocol\" for this server to one of those or to \
                 \"legacy\"."
                modern_protocol_version (String.concat ", " supported);
          }
      else begin
        client.modern <- true;
        client.protocol_version <- Some modern_protocol_version;
        client.capabilities <- List.assoc_opt "capabilities" fields;
        client.instructions <- trimmed (string_field fields "instructions");
        client.server_info <-
          (match List.assoc_opt "_meta" fields with
           | Some (Json.Object meta) ->
               List.assoc_opt "io.modelcontextprotocol/serverInfo" meta
           | _ -> None);
        Ok ()
      end
  | Ok _ ->
      Error
        {
          code = None;
          message = "Invalid server/discover result from MCP server " ^ client.name;
        }

(* List changes on a modern connection arrive on the
   subscriptions/listen stream, opened for every kind the server
   declares listChanged for. *)
let start_listen client =
  let kinds =
    match client.capabilities with
    | Some (Json.Object capabilities) ->
        List.filter
          (fun kind ->
            match List.assoc_opt kind capabilities with
            | Some (Json.Object fields) ->
                List.assoc_opt "listChanged" fields = Some (Json.Bool true)
            | _ -> false)
          [ "tools"; "prompts"; "resources" ]
    | _ -> []
  in
  let kinds =
    if
      client.declare_events && client.modern
      && (match extension_settings client.capabilities events_extension with
          | Some (Json.Object fields) ->
              List.assoc_opt "listChanged" fields = Some (Json.Bool true)
          | _ -> false)
    then kinds @ [ "events" ]
    else kinds
  in
  client.listen_kinds <- kinds;
  client.listen_generation <- client.listen_generation + 1;
  open_listen client

let server_title client =
  match client.server_info with
  | Some (Json.Object fields) -> trimmed (string_field fields "title")
  | _ -> None

let instructions client = client.instructions

let contains_exited message =
  let needle = "MCP server process exited" in
  let n = String.length message and m = String.length needle in
  let rec loop i =
    i + m <= n && (String.sub message i m = needle || loop (i + 1))
  in
  loop 0

(* Connect with the configured protocol (default auto). The
   structured error carries the pool refusal classification. *)
let connect_local_ex ?version ?elicitation ?on_tools_changed
    ?on_prompts_changed ?on_resources_changed ?(roots = true)
    ?(events = true) ?(skills = true) ?(apps = false) ~directory
    ~name ~global_timeout (local : local) =
  if local.disabled = Some true then
    Error { message = "disabled"; refusal = None }
  else
    let timeout = resolve_timeout global_timeout local.timeout in
    let startup = Option.value ~default:default_startup_timeout timeout.startup in
    let protocol = Option.value ~default:Auto local.protocol in
    let prepare client =
      client.elicitation <- elicitation;
      client.on_tools_changed <- on_tools_changed;
      client.on_prompts_changed <- on_prompts_changed;
      client.on_resources_changed <- on_resources_changed;
      client.declare_events <- events;
      client.declare_skills <- skills;
      client.declare_apps <- apps;
      client.client_capabilities <-
        client_capabilities ~events ~skills ~apps
          ~elicitation:(elicitation <> None) ~roots ();
      client
    in
    let spawn_prepared () =
      Result.map prepare (spawn ?version ~roots ~directory ~name local)
    in
    let kill client =
      client.closed <- true;
      (try Unix.close client.stdin with _ -> ());
      (try Unix.kill client.pid Sys.sigterm with _ -> ())
    in
    let legacy client timeout_ms =
      match initialize ~timeout_ms client with
      | Ok () -> Ok client
      | Error error ->
          kill client;
          Error
            {
              message = error.message;
              refusal =
                (if error.code <> None then Some Refusal_answered else None);
            }
    in
    let modern client =
      start_listen client;
      Ok client
    in
    match protocol with
    | Legacy -> (
        match spawn_prepared () with
        | Error message -> Error { message; refusal = None }
        | Ok client -> legacy client startup)
    | V2026_07_28 -> (
        match spawn_prepared () with
        | Error message -> Error { message; refusal = None }
        | Ok client -> (
            match discover ~timeout_ms:startup client with
            | Ok () -> modern client
            | Error error ->
                kill client;
                Error
                  {
                    message = error.message;
                    refusal =
                      (if error.code <> None then Some Refusal_answered else None);
                  }))
    | Auto -> (
        (* Probe first; a refused or unanswered probe falls back
           to initialize in place, a process that exits on the
           probe is respawned for it (client.ts). *)
        match spawn_prepared () with
        | Error message -> Error { message; refusal = None }
        | Ok client -> (
            let probe = min probe_timeout_ms startup in
            match discover ~timeout_ms:probe client with
            | Ok () -> modern client
            | Error error ->
                if client.closed || contains_exited error.message then begin
                  kill client;
                  match spawn_prepared () with
                  | Error message -> Error { message; refusal = None }
                  | Ok client -> legacy client startup
                end
                else legacy client startup))


let connect_local ?version ?elicitation ?on_tools_changed ?on_prompts_changed
    ?on_resources_changed ?roots ?events ?skills ?apps ~directory ~name
    ~global_timeout local =
  Result.map_error
    (fun (error : connect_error) -> error.message)
    (connect_local_ex ?version ?elicitation ?on_tools_changed
       ?on_prompts_changed ?on_resources_changed ?roots ?events ?skills ?apps
       ~directory ~name ~global_timeout local)

let close client =
  if not client.closed then begin
    client.closed <- true;
    client.listen_generation <- client.listen_generation + 1;
    client.listen_kinds <- [];
    fail_all_pending client "Connection closed";
    (try Unix.close client.stdin with _ -> ());
    if client.pid <= 0 then begin
      (try Unix.close client.stdout with _ -> ());
      (try Unix.close client.stderr with _ -> ())
    end else begin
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
                      meta = optional_object "_meta";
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
          | _ ->
              client.listed_tools <- acc;
              Ok acc)
      | Ok _ ->
          client.listed_tools <- acc;
          Ok acc
    in
    page None []


(* --- client-hosted attach over an incoming socket
   (core/src/mcp/socket-client.ts + index.ts attach): the client app
   runs the MCP server, opencode runs the MCP client over a
   connection the client opened. One JSON-RPC message per text
   frame, no batching; frames before start are buffered by the
   caller. Here the socket is bridged through a socketpair so the
   ordinary client reader/writer own the protocol: [deliver] feeds
   one inbound frame, outbound lines go to [send]. Attach runs the
   same negotiation as a local connect (discover probe, legacy
   initialize fallback) and lists tools; a failed attach closes
   the transport before reporting, like the original. --- *)

type socket_attach = {
  client : client;
  deliver : string -> unit;
  ended : unit -> unit;
}

let attach_socket ?(version = "2.5.1") ?elicitation ?on_tools_changed
    ?on_close ?on_transport ~directory ~name ~timeout_ms ~send () =
  let ours, theirs = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  (* Both ends are internal: a spawned child inheriting [theirs]
     would keep the attach transport from ever seeing EOF. *)
  Unix.set_close_on_exec ours;
  Unix.set_close_on_exec theirs;
  let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
  Unix.set_nonblock stderr_read;
  Unix.close stderr_write;
  let client =
    {
      name;
      directory;
      version;
      roots = true;
      pid = 0;
      stdin = ours;
      stdout = ours;
      stderr = stderr_read;
      stderr_tail = "";
      next_id = 0;
      progress_counter = 0;
      protocol_version = None;
      modern = false;
      instructions = None;
      server_info = None;
      capabilities = None;
      client_capabilities =
        client_capabilities ~events:false ~skills:false ~elicitation:true
          ~roots:true ();
      closed = false;
      elicitation;
      on_tools_changed;
      on_prompts_changed = None;
      on_resources_changed = None;
      on_close;
      declare_events = true;
      declare_skills = true;
      declare_apps = false;
      event_types = Hashtbl.create 8;
      event_streams = Hashtbl.create 8;
      listed_tools = [];
      pending = Hashtbl.create 16;
      mutex = Mutex.create ();
      write_mutex = Mutex.create ();
      reader_started = false;
      listen_id = None;
      listen_kinds = [];
      listen_backoff_ms = 1_000;
      listen_generation = 0;
    }
  in
  start_reader client;
  (* Outbound: newline-delimited JSON on [theirs] becomes one text
     frame per message through [send]. *)
  let outbound_closed = ref false in
  ignore
    (Thread.create
       (fun () ->
         let buffer = ref "" in
         let chunk = Bytes.create 65536 in
         let rec loop () =
           match Unix.read theirs chunk 0 (Bytes.length chunk) with
           | 0 -> outbound_closed := true
           | count ->
               buffer := !buffer ^ Bytes.sub_string chunk 0 count;
               let rec lines () =
                 match String.index_opt !buffer '\n' with
                 | Some index ->
                     let line = String.sub !buffer 0 index in
                     buffer :=
                       String.sub !buffer (index + 1)
                         (String.length !buffer - index - 1);
                     if String.trim line <> "" then
                       (try send line with _ -> ());
                     lines ()
                 | None -> ()
               in
               lines ();
               loop ()
           | exception _ -> outbound_closed := true
         in
         loop ())
       ());
  let deliver text =
    if not client.closed then
      try write_all theirs (text ^ "\n") with _ -> ()
  in
  let ended () =
    if not client.closed then begin
      client.closed <- true;
      fail_all_pending client "Connection closed";
      (try Unix.shutdown theirs Unix.SHUTDOWN_ALL with _ -> ());
      (try Unix.close theirs with _ -> ());
      Option.iter (fun callback -> callback "Connection closed") on_close
    end
  in
  (* The transport exists before the handshake: inbound frames
     must reach it while initialize is still in flight. *)
  Option.iter (fun callback -> callback deliver ended) on_transport;
  (* Client-hosted MCP (handlers/mcp.ts) speaks the legacy
     initialize handshake directly, no server/discover probe. *)
  let handshake =
    match initialize ~timeout_ms client with
    | Ok () -> Ok ()
    | Error error -> Error error.message
  in
  match handshake with
  | Error message ->
      ended ();
      Error message
  | Ok () -> (
      match tools_list ~timeout_ms client with
      | Ok _tools -> Ok { client; deliver; ended }
      | Error message ->
          ended ();
          Error message)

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

let tools_call ?elicitation ?session_id ~timeout_ms client ~name ~arguments =
  client.progress_counter <- client.progress_counter + 1;
  let params =
    Json.Object
      [
        ("name", Json.String name);
        ("arguments", Option.value ~default:(Json.Object []) arguments);
        ( "_meta",
          Json.Object
            ((match session_id with
              | Some session_id ->
                  [ ("ai.opencode/sessionID", Json.String session_id) ]
              | None -> [])
            @ [
                ( "progressToken",
                  Json.Number (string_of_int client.progress_counter) );
              ]) );
      ]
  in
  let call () =
    request_input_ex ?elicitation client ~timeout_ms "tools/call" params
  in
  let result =
    match call () with
    | Error error
      when client.modern && error.code = Some header_mismatch_code -> (
        (* Headers mirrored from a stale definition: relist and
           retry once with the fresh definition. *)
        match tools_list ~timeout_ms client with
        | Ok _ -> call ()
        | Error _ -> Error error)
    | result -> result
  in
  match Result.map_error (fun (error : rpc_error) -> error.message) result with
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

(* ---------- prompts / resources catalog ---------- *)

let decode_prompt ~server value =
  match value with
  | Json.Object fields -> (
      match string_field fields "name" with
      | Some name when name <> "" ->
          Some
            {
              server;
              name;
              title = string_field fields "title";
              description = string_field fields "description";
              arguments =
                (match List.assoc_opt "arguments" fields with
                 | Some (Json.Array items) ->
                     List.filter_map
                       (function
                         | Json.Object argument -> (
                             match string_field argument "name" with
                             | Some name ->
                                 Some
                                   {
                                     name;
                                     title = string_field argument "title";
                                     description =
                                       string_field argument "description";
                                     required = bool_field argument "required";
                                   }
                             | None -> None)
                         | _ -> None)
                       items
                 | _ -> []);
              raw = value;
            }
      | _ -> None)
  | _ -> None

let decode_resource ~server value =
  match value with
  | Json.Object fields -> (
      match (string_field fields "name", string_field fields "uri") with
      | Some name, Some uri ->
          Some
            {
              server;
              name;
              uri;
              title = string_field fields "title";
              description = string_field fields "description";
              mime_type = string_field fields "mimeType";
              raw = value;
            }
      | _ -> None)
  | _ -> None

let decode_resource_template ~server value =
  match value with
  | Json.Object fields -> (
      match (string_field fields "name", string_field fields "uriTemplate") with
      | Some name, Some uri_template ->
          Some
            {
              server;
              name;
              uri_template;
              title = string_field fields "title";
              description = string_field fields "description";
              mime_type = string_field fields "mimeType";
              raw = value;
            }
      | _ -> None)
  | _ -> None

(* Cursor-paginated catalog list; unadvertised capability lists
   empty without a request (client.ts advertised). *)
let catalog_list ~capability ~method_name ~key ~decode ~timeout_ms client =
  if not (advertised client capability) then Ok []
  else
    let rec page cursor acc =
      let params =
        match cursor with
        | Some cursor -> Json.Object [ ("cursor", Json.String cursor) ]
        | None -> Json.Object []
      in
      match request client ~timeout_ms method_name params with
      | Error _ as error -> error
      | Ok (Json.Object fields) ->
          let items =
            match List.assoc_opt key fields with
            | Some (Json.Array items) ->
                List.filter_map (decode ~server:client.name) items
            | _ -> []
          in
          let acc = acc @ items in
          (match string_field fields "nextCursor" with
           | Some cursor when cursor <> "" -> page (Some cursor) acc
           | _ -> Ok acc)
      | Ok _ -> Ok acc
    in
    page None []

let prompts_list ~timeout_ms client =
  catalog_list ~capability:"prompts" ~method_name:"prompts/list"
    ~key:"prompts" ~decode:decode_prompt ~timeout_ms client

let resources_list ~timeout_ms client =
  catalog_list ~capability:"resources" ~method_name:"resources/list"
    ~key:"resources" ~decode:decode_resource ~timeout_ms client

let resource_templates_list ~timeout_ms client =
  catalog_list ~capability:"resources"
    ~method_name:"resources/templates/list" ~key:"resourceTemplates"
    ~decode:decode_resource_template ~timeout_ms client

(* prompts/get; arguments default to {} (client.ts prompt). *)
let prompt_get ?elicitation ~timeout_ms client ~name ~args =
  let params =
    Json.Object
      [
        ("name", Json.String name);
        ( "arguments",
          Json.Object
            (List.map (fun (key, value) -> (key, Json.String value)) args) );
      ]
  in
  match request_input ?elicitation client ~timeout_ms "prompts/get" params with
  | Error _ as error -> error
  | Ok (Json.Object fields as raw) ->
      Ok
        {
          description = string_field fields "description";
          messages =
            (match List.assoc_opt "messages" fields with
             | Some (Json.Array items) ->
                 List.filter_map
                   (function
                     | Json.Object message -> (
                         match
                           ( string_field message "role",
                             List.assoc_opt "content" message )
                         with
                         | Some role, Some content -> Some { role; content }
                         | _ -> None)
                     | _ -> None)
                   items
             | _ -> []);
          raw;
        }
  | Ok raw -> Ok { description = None; messages = []; raw }

let decode_resource_part value =
  match value with
  | Json.Object fields -> (
      let meta =
        match List.assoc_opt "_meta" fields with
        | Some (Json.Object _ as meta) -> Some meta
        | _ -> None
      in
      match string_field fields "uri" with
      | None -> None
      | Some uri -> (
          match string_field fields "text" with
          | Some text ->
              Some
                (Resource_text
                   { uri; text; mime_type = string_field fields "mimeType"; meta })
          | None -> (
              match string_field fields "blob" with
              | Some blob ->
                  Some
                    (Resource_blob
                       {
                         uri;
                         blob;
                         mime_type = string_field fields "mimeType";
                         meta;
                       })
              | None -> None)))
  | _ -> None

(* resources/read; None when the server does not advertise
   resources (client.ts readResource). *)
let read_resource ?elicitation ~timeout_ms client ~uri =
  if not (advertised client "resources") then Ok None
  else
    match
      request_input ?elicitation client ~timeout_ms "resources/read"
        (Json.Object [ ("uri", Json.String uri) ])
    with
    | Error _ as error -> error
    | Ok (Json.Object fields) ->
        Ok
          (Some
             {
               server = client.name;
               uri;
               contents =
                 (match List.assoc_opt "contents" fields with
                  | Some (Json.Array items) ->
                      List.filter_map decode_resource_part items
                  | _ -> []);
             })
    | Ok _ -> Ok (Some { server = client.name; uri; contents = [] })

(* plugin/command.ts promptMessageText: text, or an embedded text
   resource; binary resources and media have no text to send. *)
let prompt_message_text content =
  match content with
  | Json.Object fields -> (
      match string_field fields "type" with
      | Some "text" -> Option.value ~default:"" (string_field fields "text")
      | Some "resource" -> (
          match List.assoc_opt "resource" fields with
          | Some (Json.Object resource) ->
              Option.value ~default:"" (string_field resource "text")
          | _ -> "")
      | _ -> "")
  | _ -> ""

(* ---------- MCP Events / Skills on a local connection ---------- *)

let events_offered client =
  client.declare_events && client.modern
  && extension_offered client.capabilities events_extension

let skills_offered client =
  client.declare_skills && advertised client "resources"
  && extension_offered client.capabilities skills_extension

let events_list ~timeout_ms client =
  if not (events_offered client) then
    Error ("MCP server " ^ client.name ^ " offers no events")
  else
    let rec page index cursor acc =
      if index >= 100 then Ok acc
      else
        let params =
          match cursor with
          | Some cursor -> Json.Object [ ("cursor", Json.String cursor) ]
          | None -> Json.Object []
        in
        match request client ~timeout_ms "events/list" params with
        | Error _ as error -> error
        | Ok (Json.Object fields) ->
            let items =
              match List.assoc_opt "events" fields with
              | Some (Json.Array items) -> items
              | _ -> []
            in
            let acc = acc @ items in
            (match string_field fields "nextCursor" with
             | Some cursor -> page (index + 1) (Some cursor) acc
             | None -> Ok acc)
        | Ok _ -> Ok acc
    in
    match page 0 None [] with
    | Error _ as error -> error
    | Ok raw ->
        let known = Hashtbl.create 8 in
        List.iter
          (fun entry ->
            match decode_event_type entry with
            | Some event_type -> (
                match known_event_of event_type with
                | Some known_entry ->
                    Hashtbl.replace known event_type.name known_entry
                | None -> ())
            | None -> ())
          raw;
        client.event_types <- known;
        Ok
          (Hashtbl.fold (fun _ entry acc -> entry.event_type :: acc) known []
          |> List.sort (fun (a : event_type) (b : event_type) -> String.compare a.name b.name))

let events_check ~timeout_ms client ~name ~arguments =
  let known =
    match Hashtbl.find_opt client.event_types name with
    | Some _ as known -> known
    | None -> (
        match events_list ~timeout_ms client with
        | Ok _ -> Hashtbl.find_opt client.event_types name
        | Error _ -> None)
  in
  match known with
  | Some known when List.mem "push" known.event_type.delivery ->
      if known.arguments_match (Option.value ~default:(Json.Object []) arguments)
      then Ok ()
      else
        Error
          (Event_rejected
             {
               code = -32602;
               message =
                 Printf.sprintf
                   "Arguments for %s do not match its inputSchema" name;
             })
  | _ ->
      Error
        (Event_rejected
           {
             code = -32023;
             message =
               Printf.sprintf "No push event type %s on MCP server %s" name
                 client.name;
           })

let events_stream ~timeout_ms client ~name ?arguments ?cursor ?max_age_ms
    ~on_message () =
  match events_check ~timeout_ms client ~name ~arguments with
  | Error _ as error -> error
  | Ok () ->
      let params =
        Json.Object
          ([ ("name", Json.String name) ]
          @ (match arguments with
             | Some arguments -> [ ("arguments", arguments) ]
             | None -> [])
          @ (match cursor with
             | Some (Some cursor) -> [ ("cursor", Json.String cursor) ]
             | Some None -> [ ("cursor", Json.Null) ]
             | None -> [])
          @
          match (cursor, max_age_ms) with
          | Some (Some _), None -> [ ("maxAgeMs", Json.Number "3600000") ]
          | _, Some max_age ->
              [ ("maxAgeMs", Json.Number (string_of_int max_age)) ]
          | _ -> [])
      in
      let rec attempt retried =
        let id = client.next_id in
        client.next_id <- id + 1;
        let stream = create_event_stream name in
        Hashtbl.replace client.event_streams id stream;
        let entry = { outcome = None; wake = stream.wake_w } in
        Mutex.lock client.mutex;
        Hashtbl.replace client.pending id entry;
        Mutex.unlock client.mutex;
        let sent =
          send_json client
            (Json.Object
               [
                 ("jsonrpc", Json.String "2.0");
                 ("id", Json.Number (string_of_int id));
                 ("method", Json.String "events/stream");
                 ("params", with_envelope client params);
               ])
        in
        let finish result =
          Hashtbl.remove client.event_streams id;
          Mutex.lock client.mutex;
          Hashtbl.remove client.pending id;
          Mutex.unlock client.mutex;
          (try Unix.close stream.wake_r with _ -> ());
          (try Unix.close stream.wake_w with _ -> ());
          result
        in
        match sent with
        | Error message -> finish (Error (Event_failed message))
        | Ok () ->
            let cancel () =
              ignore
                (send_json client
                   (Json.Object
                      [
                        ("jsonrpc", Json.String "2.0");
                        ("method", Json.String "notifications/cancelled");
                        ( "params",
                          Json.Object
                            [
                              ("requestId", Json.Number (string_of_int id));
                              ("reason", Json.String "cancelled");
                            ] );
                      ]))
            in
            let rec loop () =
              let messages =
                Mutex.lock stream.queue_mutex;
                let drained = ref [] in
                while not (Queue.is_empty stream.queue) do
                  drained := Queue.pop stream.queue :: !drained
                done;
                Mutex.unlock stream.queue_mutex;
                List.rev !drained
              in
              List.iter
                (fun message ->
                  match message with
                  | Event_event { name = event_name; data; _ } ->
                      let known = Hashtbl.find_opt client.event_types name in
                      if
                        event_name = name
                        && Option.fold ~none:false
                             ~some:(fun known -> known.data_match data)
                             known
                      then on_message message
                  | _ -> on_message message)
                messages;
              match stream.terminated with
              | Some error ->
                  cancel ();
                  finish (Error (Event_terminated error))
              | None -> (
                  match entry.outcome with
                  | Some (Ok _) -> finish (Ok ())
                  | Some (Error error) ->
                      if (not retried) && error.code = Some header_mismatch_code
                      then begin
                        ignore (finish (Ok ()));
                        match events_list ~timeout_ms client with
                        | Ok _ -> attempt true
                        | Error message -> Error (Event_failed message)
                      end
                      else
                        finish
                          (Error
                             (match error.code with
                              | Some code
                                when List.mem code
                                       [ -32601; -32602; -32023; -32024; -32026 ] ->
                                  Event_rejected
                                    { code; message = error.message }
                              | _ -> Event_failed error.message))
                  | None ->
                      let silence_deadline =
                        stream.last_heard
                        +. (float_of_int stream.silence_ms /. 1000.0)
                      in
                      let remaining = silence_deadline -. Unix.gettimeofday () in
                      if remaining <= 0.0 then begin
                        cancel ();
                        finish
                          (Error
                             (Event_failed
                                (Printf.sprintf
                                   "MCP server %s stopped sending event stream heartbeats"
                                   client.name)))
                      end
                      else begin
                        (match Unix.select [ stream.wake_r ] [] [] remaining with
                         | [ _ ], _, _ ->
                             let chunk = Bytes.create 64 in
                             ignore (Unix.read stream.wake_r chunk 0 64)
                         | _ -> ());
                        loop ()
                      end)
            in
            loop ()
      in
      attempt false

let skills_list ~timeout_ms client =
  if not (skills_offered client) then
    Error ("MCP server " ^ client.name ^ " does not offer skills")
  else
    match request client ~timeout_ms "skills/list" (Json.Object []) with
    | Error _ as error -> error
    | Ok (Json.Object fields) ->
        Ok
          (match List.assoc_opt "skills" fields with
           | Some (Json.Array items) -> decode_skills items
           | _ -> [])
    | Ok _ -> Ok []

let skills_get ~timeout_ms client ~uri =
  if not (skills_offered client) then
    Error ("MCP server " ^ client.name ^ " does not offer skills")
  else
    match
      request client ~timeout_ms "skills/get"
        (Json.Object [ ("uri", Json.String uri) ])
    with
    | Error _ as error -> error
    | Ok (Json.Object fields as result) -> (
        let entry =
          match List.assoc_opt "skill" fields with
          | Some entry -> entry
          | None -> result
        in
        match decode_skill entry with
        | Some skill -> Ok skill
        | None -> Error ("Invalid MCP skill entry for " ^ uri))
    | Ok _ -> Error ("Invalid MCP skill entry for " ^ uri)

let skills_read ~timeout_ms client (skill : skill) ?ref () =
  let uri = skill_file_uri skill ref in
  match read_resource ~timeout_ms client ~uri with
  | Error error -> Error (`Failed error)
  | Ok None ->
      Error (`Failed ("MCP server " ^ client.name ^ " offers no resources"))
  | Ok (Some content) -> (
      let file =
        List.find_map
          (function
            | Resource_text { uri = part_uri; text; _ } when part_uri = uri ->
                Some { uri; text = Some text; blob = None }
            | Resource_blob { uri = part_uri; blob; _ } when part_uri = uri ->
                Some { uri; text = None; blob = Some blob }
            | _ -> None)
          content.contents
      in
      match file with
      | None -> Error (`Failed ("MCP skill file " ^ uri ^ " was not served"))
      | Some file -> (
          match verify_skill_file skill ~uri file with
          | Ok file -> Ok file
          | Error mismatch -> Error (`Mismatch mismatch)))

let () =
  events_relist_hook :=
    fun client -> ignore (events_list ~timeout_ms:30_000 client)
