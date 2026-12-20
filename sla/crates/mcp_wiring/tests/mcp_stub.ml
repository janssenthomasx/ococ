(* Mcp stub: the config / status / catalog types and pure
   helpers of lib/mcp.ml for real (decode_config, resolve_timeout,
   tool_name, render_list, app_view, decode_skill,
   prompt_message_text, resolve_cwd with a scripted HOME), and
   the stdio client as a scripted host: per server name a queue
   of connect outcomes, each carrying queued catalog / call /
   prompt / resource / skill / event outcomes. Unscripted
   requests fail deterministically ("unscripted ..."). *)

type timeout = {
  startup : int option;
  catalog : int option;
  execution : int option;
}

let no_timeout = { startup = None; catalog = None; execution = None }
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

let server_codemode = function
  | Local local -> local.codemode <> Some false
  | Remote remote -> remote.codemode <> Some false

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

let disabled_field fields =
  match bool_field fields "disabled" with
  | Some _ as value -> value
  | None -> Option.map not (bool_field fields "enabled")

let decode_oauth fields =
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

let namespace server = normalized_name server

let tool_name server tool =
  String.map (fun c -> if c = '.' then '_' else c) (namespace server)
  ^ "_" ^ normalized_name tool

type tool = {
  server : string;
  name : string;
  mutable title : string option;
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

type prompt_argument = {
  name : string;
  mutable title : string option;
  description : string option;
  required : bool option;
}

type prompt = {
  server : string;
  name : string;
  mutable title : string option;
  description : string option;
  arguments : prompt_argument list;
  raw : Json.t;
}

type resource = {
  server : string;
  name : string;
  uri : string;
  mutable title : string option;
  description : string option;
  mime_type : string option;
  raw : Json.t;
}

type resource_template = {
  server : string;
  name : string;
  uri_template : string;
  mutable title : string option;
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

type connect_refusal = Refusal_answered | Refusal_missing | Refusal_repeats

type connect_error = { message : string; refusal : connect_refusal option }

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

(* Scripted HOME for resolve_cwd (the SLA side injects the same). *)
let scripted_home = ref (Some "/home/test")

let resolve_cwd directory cwd =
  match cwd with
  | None -> directory
  | Some path ->
      let path =
        if path = "~" then Option.value !scripted_home ~default:path
        else if String.length path > 2 && String.sub path 0 2 = "~/" then
          match !scripted_home with
          | Some home -> Filename.concat home (String.sub path 2 (String.length path - 2))
          | None -> path
        else path
      in
      if Filename.is_relative path then Filename.concat directory path else path

(* ---------- scripted client ---------- *)

type call_outcome =
  | Call_ok of call_result
  | Call_err of string
  | Call_elicit of form_request * call_outcome
  | Call_raise_unix
  | Call_raise_sys of string
  | Call_raise_fail of string

type attempt = {
  mutable modern : bool;
  mutable title : string option;
  mutable instructions_text : string option;
  tools_q : (tool list, string) result list ref;
  prompts_q : (prompt list, string) result list ref;
  skills_q : (skill list, string) result list ref;
  resources_q : (resource list, string) result list ref;
  templates_q : (resource_template list, string) result list ref;
  calls : (string, call_outcome list ref) Hashtbl.t;
  prompt_get_q : (prompt_result, string) result list ref;
  read_resource_q : (resource_content option, string) result list ref;
  skills_get_q : (skill, string) result list ref;
  skills_read_q :
    (skill_file, [ `Failed of string | `Mismatch of skill_mismatch ]) result
    list
    ref;
  events_list_q : (event_type list, string) result list ref;
  events_stream_q : (event_message list * (unit, event_stream_error) result) list ref;
}

type connect_outcome =
  | Connect_ok of attempt
  | Connect_err of connect_error

let scripts : (string, connect_outcome list ref) Hashtbl.t = Hashtbl.create 8

let script name outcomes =
  Hashtbl.replace scripts name (ref outcomes)

let pop queue default =
  match !queue with
  | outcome :: rest ->
      queue := rest;
      outcome
  | [] -> default

type client = {
  name : string;
  attempt : attempt;
  mutable modern : bool;
  mutable elicitation : elicitation_handler option;
  mutable on_tools_changed : (unit -> unit) option;
  mutable on_prompts_changed : (unit -> unit) option;
  mutable on_resources_changed : (unit -> unit) option;
  mutable closed : bool;
}

let clients : (string, client) Hashtbl.t = Hashtbl.create 8

let last_client name = Hashtbl.find_opt clients name

let refusal_name = function
  | None -> "-"
  | Some Refusal_answered -> "answered"
  | Some Refusal_missing -> "missing"
  | Some Refusal_repeats -> "repeats"

let connect_local_ex ?version ?elicitation ?on_tools_changed
    ?on_prompts_changed ?on_resources_changed ?(roots = true)
    ?(events = true) ?(skills = true) ?(apps = false) ~directory
    ~name ~global_timeout (local : local) =
  ignore version;
  ignore global_timeout;
  Mwlog.add
    (Printf.sprintf
       "mcp.connect_local %s dir=%s roots=%b events=%b skills=%b apps=%b \
        elicitation=%b protocol=%s cmd=%s"
       name directory roots events skills apps (elicitation <> None)
       (match local.protocol with
        | Some protocol -> protocol_to_string protocol
        | None -> "-")
       (String.concat " " local.command));
  if local.disabled = Some true then
    Error { message = "disabled"; refusal = None }
  else
    match Hashtbl.find_opt scripts name with
    | None -> Error { message = "unscripted connect " ^ name; refusal = None }
    | Some queue -> (
        match pop queue (Connect_err { message = "unscripted connect " ^ name; refusal = None }) with
        | Connect_err failure -> Error failure
        | Connect_ok attempt ->
            let client =
              {
                name;
                attempt;
                modern = attempt.modern;
                elicitation;
                on_tools_changed;
                on_prompts_changed;
                on_resources_changed;
                closed = false;
              }
            in
            Hashtbl.replace clients name client;
            Ok client)

let close client =
  Mwlog.add ("mcp.close " ^ client.name);
  client.closed <- true

let server_title client = client.attempt.title

let instructions client = client.attempt.instructions_text

let tools_list ?(codemode = true) ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "mcp.tools_list %s codemode=%b timeout=%d" client.name
       codemode timeout_ms);
  pop client.attempt.tools_q (Error "unscripted tools_list")

let rec run_call_outcome client elicitation = function
  | Call_ok result -> Ok result
  | Call_err message -> Error message
  | Call_elicit (request, next) ->
      let handler =
        match elicitation with
        | Some _ as handler -> handler
        | None -> client.elicitation
      in
      (match handler with
       | Some handler ->
           let state = handler.ask request in
           Mwlog.add
             (Printf.sprintf "mcp.elicit %s -> %s" client.name
                (match state with
                 | Answered answer ->
                     "answered " ^ Json.to_string (Json.Object answer)
                 | Not_answered -> "not_answered"))
       | None -> Mwlog.add ("mcp.elicit " ^ client.name ^ " -> no-handler"));
      run_call_outcome client elicitation next
  | Call_raise_unix -> raise (Unix.Unix_error (Unix.ENOENT, "open", "x"))
  | Call_raise_sys message -> raise (Sys_error message)
  | Call_raise_fail message -> failwith message

let tools_call ?elicitation ?session_id ~timeout_ms client ~name ~arguments =
  Mwlog.add
    (Printf.sprintf "mcp.tools_call %s tool=%s session=%s timeout=%d args=%s"
       client.name name
       (Option.value session_id ~default:"-")
       timeout_ms
       (match arguments with
        | Some json -> Json.to_string json
        | None -> "-"));
  match Hashtbl.find_opt client.attempt.calls name with
  | None -> Error ("unscripted tools_call " ^ name)
  | Some queue -> run_call_outcome client elicitation (pop queue (Call_err "unscripted tools_call"))

let prompts_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "mcp.prompts_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.prompts_q (Error "unscripted prompts_list")

let prompt_get ?elicitation ~timeout_ms client ~name ~args =
  ignore elicitation;
  Mwlog.add
    (Printf.sprintf "mcp.prompt_get %s name=%s timeout=%d args=%s" client.name
       name timeout_ms
       (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) args)));
  pop client.attempt.prompt_get_q (Error "unscripted prompt_get")

let resources_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "mcp.resources_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.resources_q (Error "unscripted resources_list")

let resource_templates_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "mcp.templates_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.templates_q (Error "unscripted templates_list")

let read_resource ?elicitation ~timeout_ms client ~uri =
  ignore elicitation;
  Mwlog.add
    (Printf.sprintf "mcp.read_resource %s uri=%s timeout=%d" client.name uri
       timeout_ms);
  pop client.attempt.read_resource_q (Error "unscripted read_resource")

let skills_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "mcp.skills_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.skills_q (Error "unscripted skills_list")

let skills_get ~timeout_ms client ~uri =
  Mwlog.add
    (Printf.sprintf "mcp.skills_get %s uri=%s timeout=%d" client.name uri
       timeout_ms);
  pop client.attempt.skills_get_q (Error "unscripted skills_get")

let skills_read ~timeout_ms client (skill : skill) ?ref () =
  Mwlog.add
    (Printf.sprintf "mcp.skills_read %s uri=%s ref=%s timeout=%d" client.name
       skill.uri
       (Option.value ref ~default:"-")
       timeout_ms);
  pop client.attempt.skills_read_q (Error (`Failed "unscripted skills_read"))

let events_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "mcp.events_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.events_list_q (Error "unscripted events_list")

let events_stream ~timeout_ms client ~name ?arguments ?cursor ?max_age_ms
    ~on_message () =
  Mwlog.add
    (Printf.sprintf
       "mcp.events_stream %s name=%s timeout=%d args=%s cursor=%s max_age=%s"
       client.name name timeout_ms
       (match arguments with
        | Some json -> Json.to_string json
        | None -> "-")
       (match cursor with
        | Some (Some cursor) -> cursor
        | Some None -> "null"
        | None -> "-")
       (match max_age_ms with
        | Some ms -> string_of_int ms
        | None -> "-"));
  let messages, result = pop client.attempt.events_stream_q ([], Error (Event_failed "unscripted events_stream")) in
  List.iter on_message messages;
  result

(* Driver hooks: fire the wiring's change callbacks / elicitation
   completion the way a server notification would. *)
let fire_tools_changed client =
  Option.iter (fun f -> f ()) client.on_tools_changed

let fire_prompts_changed client =
  Option.iter (fun f -> f ()) client.on_prompts_changed

let fire_resources_changed client =
  Option.iter (fun f -> f ()) client.on_resources_changed

let complete_elicitation client ~server ~elicitation_id =
  match client.elicitation with
  | Some handler -> handler.complete ~server ~elicitation_id
  | None -> ()

let new_form_id client =
  match client.elicitation with
  | Some handler -> Some (handler.new_form_id ())
  | None -> None
