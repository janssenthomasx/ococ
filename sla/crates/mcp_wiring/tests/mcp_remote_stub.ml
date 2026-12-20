(* Mcp_remote stub: error/status/auth text and the token
   decision logic of lib/mcp_remote.ml for real, and the
   streamable-HTTP client as a scripted host mirroring the Mcp
   stub's attempt queues. A scripted attempt may drive the
   auth provider (token / on_unauthorized) at connect time and
   before each request, the way the real transport presents
   the credential. *)

type challenge = {
  resource_metadata_url : string option;
  scope : string option;
}

type error =
  | Needs_auth of { server : string; message : string; challenge : challenge }
  | Session_expired of { server : string }
  | Request_interrupted of { server : string }
  | Reply_lost of { server : string }
  | Http of { status : int; message : string }
  | Rpc of string
  | Rpc_code of { code : int; message : string }
  | Transport of string

type connect_error = { error : error; refusal : Mcp.connect_refusal option }

let error_to_string = function
  | Needs_auth { message; _ } -> message
  | Session_expired { server } ->
      Printf.sprintf "MCP server session expired: %s" server
  | Request_interrupted { server } ->
      Printf.sprintf
        "MCP request to %s was interrupted when the connection was replaced"
        server
  | Reply_lost { server } ->
      Printf.sprintf
        "MCP request to %s lost its reply: the response stream ended and \
         could not be resumed"
        server
  | Http { status; message } -> Printf.sprintf "HTTP %d: %s" status message
  | Rpc message -> message
  | Rpc_code { message; _ } -> message
  | Transport message -> message

let status_of_error = function
  | Needs_auth { message; _ } -> Mcp.Needs_auth message
  | error -> Mcp.Failed (error_to_string error)

let auth_no_servers = "No OAuth-capable MCP servers configured"

let auth_example_info =
  "Remote MCP servers support OAuth by default. Add one with `opencode mcp add` or in opencode.json:\n\n  \"mcp\": {\n    \"servers\": {\n      \"my-server\": {\n        \"type\": \"remote\",\n        \"url\": \"https://example.com/mcp\"\n      }\n    }\n  }"

let auth_not_found name = Printf.sprintf "MCP server not found: %s" name

let auth_not_oauth_capable name =
  Printf.sprintf "MCP server \"%s\" is not an OAuth-capable remote server" name

let auth_expired name =
  Printf.sprintf "%s has expired credentials. Re-authenticating..." name

let auth_already_valid name =
  Printf.sprintf "%s already has valid credentials. Re-authenticate?" name

let auth_pass_name =
  "Pass an MCP server name when running without an interactive terminal"

let status_hint = function
  | Mcp.Needs_auth _ -> Some "needs authentication"
  | Mcp.Failed _ -> Some "failed"
  | Mcp.Disabled -> Some "disabled"
  | Mcp.Connected | Mcp.Pending -> None

type auth_choice = {
  integration_id : string;
  label : string;
  connected : bool;
  hint : string option;
}

let auth_choices servers =
  servers
  |> List.filter (fun (_, _, oauth_capable, _) -> oauth_capable)
  |> List.map (fun (name, integration_id, _, (status, connected)) ->
         { integration_id; label = name; connected; hint = status_hint status })
  |> List.sort (fun a b ->
         match String.compare a.label b.label with
         | 0 -> String.compare a.integration_id b.integration_id
         | order -> order)

let logout_no_credentials name =
  Printf.sprintf "No stored credentials for %s" name

let logout_removed name =
  Printf.sprintf "Removed OAuth credentials for %s" name

type auth_provider = {
  token : unit -> string option;
  on_unauthorized : challenge -> (unit, string) result;
}

let anonymous_provider =
  { token = (fun () -> None); on_unauthorized = (fun _ -> Error "no credential") }

type discovery = {
  authorization_server : string;
  metadata : Json.t option;
  resource : string option;
}

type client_information = {
  client_id : string;
  client_secret : string option;
  redirect_uris : string list option;
  raw : Json.t;
}

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let decode_client_information = function
  | Json.Object fields as raw -> (
      match string_field fields "client_id" with
      | Some client_id ->
          Some
            {
              client_id;
              client_secret = string_field fields "client_secret";
              redirect_uris =
                (match List.assoc_opt "redirect_uris" fields with
                 | Some (Json.Array items) ->
                     Some
                       (List.filter_map
                          (function Json.String text -> Some text | _ -> None)
                          items)
                 | _ -> None);
              raw;
            }
      | None -> None)
  | _ -> None

let metadata_field credential key =
  match credential with
  | Credential.OAuth { metadata = Some fields; _ } ->
      List.assoc_opt key fields
  | _ -> None

let client_from_credential credential =
  match metadata_field credential "client" with
  | Some raw -> decode_client_information raw
  | None -> None

let discovery_from_credential credential =
  match metadata_field credential "discovery" with
  | Some (Json.Object fields) -> (
      match string_field fields "authorizationServer" with
      | Some authorization_server ->
          Some
            {
              authorization_server;
              metadata = None;
              resource = string_field fields "resource";
            }
      | None -> None)
  | _ -> None

let refresh_ahead_ms = 30_000

let refresh_rejected code =
  List.mem code [ "invalid_grant"; "invalid_client"; "unauthorized_client" ]

type refresh_decision =
  | Present of string option
  | Refresh_ahead
  | Needs_login

let token_decision ~now_ms ~spent credential =
  match credential with
  | Some (Credential.OAuth { access; refresh; _ } as value) ->
      if
        refresh <> "" && Some refresh <> spent
        && discovery_from_credential value <> None
        && Credential.expiring ~margin_ms:refresh_ahead_ms ~now_ms value
      then Refresh_ahead
      else Present (Some access)
  | _ -> Present None

type unauthorized_outcome =
  | Retry_with_new_token
  | Sign_out_and_needs_auth
  | Keep_and_fail of string

let unauthorized_outcome ~has_refresh ~refresh_result =
  if not has_refresh then Sign_out_and_needs_auth
  else
    match refresh_result with
    | Ok () -> Retry_with_new_token
    | Error code when refresh_rejected code -> Sign_out_and_needs_auth
    | Error code ->
        Keep_and_fail
          (Printf.sprintf "Could not refresh the OAuth token: %s" code)

(* ---------- scripted client ---------- *)

type call_outcome =
  | Call_ok of Mcp.call_result
  | Call_err of error
  | Call_elicit of Mcp.form_request * call_outcome
  | Call_unauthorized of call_outcome
      (* drive provider.on_unauthorized, then continue *)

type provider_step = Present_token | Unauthorized

type attempt = {
  mutable modern : bool;
  mutable title : string option;
  mutable instructions_text : string option;
  mutable provider_steps : provider_step list;
  tools_q : (Mcp.tool list, error) result list ref;
  prompts_q : (Mcp.prompt list, error) result list ref;
  skills_q : (Mcp.skill list, error) result list ref;
  resources_q : (Mcp.resource list, error) result list ref;
  templates_q : (Mcp.resource_template list, error) result list ref;
  calls : (string, call_outcome list ref) Hashtbl.t;
  prompt_get_q : (Mcp.prompt_result, error) result list ref;
  read_resource_q : (Mcp.resource_content option, error) result list ref;
  skills_get_q : (Mcp.skill, error) result list ref;
  skills_read_q :
    (Mcp.skill_file, [ `Failed of string | `Mismatch of Mcp.skill_mismatch ])
    result
    list
    ref;
  events_list_q : (Mcp.event_type list, error) result list ref;
  events_stream_q :
    (Mcp.event_message list * (unit, Mcp.event_stream_error) result) list ref;
}

type connect_outcome =
  | Connect_ok of attempt
  | Connect_err of connect_error

let scripts : (string, connect_outcome list ref) Hashtbl.t = Hashtbl.create 8

let script name outcomes = Hashtbl.replace scripts name (ref outcomes)

let pop queue default =
  match !queue with
  | outcome :: rest ->
      queue := rest;
      outcome
  | [] -> default

type client = {
  name : string;
  attempt : attempt;
  provider : auth_provider;
  mutable modern : bool;
  mutable elicitation : Mcp.elicitation_handler option;
  mutable on_tools_changed : (unit -> unit) option;
  mutable on_prompts_changed : (unit -> unit) option;
  mutable on_resources_changed : (unit -> unit) option;
  mutable closed : bool;
}

let clients : (string, client) Hashtbl.t = Hashtbl.create 8

let last_client name = Hashtbl.find_opt clients name

let run_provider_steps name provider steps =
  List.iter
    (function
      | Present_token ->
          Mwlog.add
            (Printf.sprintf "remote.token %s -> %s" name
               (Option.value (provider.token ()) ~default:"-"))
      | Unauthorized ->
          let challenge =
            { resource_metadata_url = Some "https://auth.example/.well-known"; scope = None }
          in
          Mwlog.add
            (Printf.sprintf "remote.unauthorized %s -> %s" name
               (match provider.on_unauthorized challenge with
                | Ok () -> "ok"
                | Error message -> "error " ^ message)))
    steps

let connect_remote_ex ?(version = "unknown") ?(provider = anonymous_provider)
    ?elicitation ?on_tools_changed ?on_prompts_changed ?on_resources_changed
    ?on_session_expired:_ ?(events = true) ?(skills = true) ?(apps = false)
    ?(roots = true) ~directory ~name ~global_timeout (config : Mcp.remote) =
  ignore version;
  ignore global_timeout;
  Mwlog.add
    (Printf.sprintf
       "remote.connect %s dir=%s url=%s roots=%b events=%b skills=%b apps=%b \
        elicitation=%b protocol=%s"
       name directory config.url roots events skills apps
       (elicitation <> None)
       (match config.protocol with
        | Some protocol -> Mcp.protocol_to_string protocol
        | None -> "-"));
  if config.disabled = Some true then
    Error { error = Transport "disabled"; refusal = None }
  else
    match Hashtbl.find_opt scripts name with
    | None ->
        Error { error = Transport ("unscripted connect " ^ name); refusal = None }
    | Some queue -> (
        match pop queue (Connect_err { error = Transport ("unscripted connect " ^ name); refusal = None }) with
        | Connect_err failure -> Error failure
        | Connect_ok attempt ->
            run_provider_steps name provider attempt.provider_steps;
            let client =
              {
                name;
                attempt;
                provider;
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
  Mwlog.add ("remote.close " ^ client.name);
  client.closed <- true

let server_title client = client.attempt.title

let instructions client = client.attempt.instructions_text

let tools_list ?(codemode = true) ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "remote.tools_list %s codemode=%b timeout=%d" client.name
       codemode timeout_ms);
  pop client.attempt.tools_q (Error (Rpc "unscripted tools_list"))

let rec run_call_outcome client elicitation = function
  | Call_ok result -> Ok result
  | Call_err error -> Error error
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
             (Printf.sprintf "remote.elicit %s -> %s" client.name
                (match state with
                 | Mcp.Answered answer ->
                     "answered " ^ Json.to_string (Json.Object answer)
                 | Mcp.Not_answered -> "not_answered"))
       | None -> Mwlog.add ("remote.elicit " ^ client.name ^ " -> no-handler"));
      run_call_outcome client elicitation next
  | Call_unauthorized next ->
      run_provider_steps client.name client.provider [ Unauthorized ];
      run_call_outcome client elicitation next

let tools_call ?elicitation ?session_id ~timeout_ms client ~name ~arguments =
  Mwlog.add
    (Printf.sprintf "remote.tools_call %s tool=%s session=%s timeout=%d args=%s"
       client.name name
       (Option.value session_id ~default:"-")
       timeout_ms
       (match arguments with
        | Some json -> Json.to_string json
        | None -> "-"));
  match Hashtbl.find_opt client.attempt.calls name with
  | None -> Error (Rpc ("unscripted tools_call " ^ name))
  | Some queue -> run_call_outcome client elicitation (pop queue (Call_err (Rpc "unscripted tools_call")))

let prompts_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "remote.prompts_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.prompts_q (Error (Rpc "unscripted prompts_list"))

let prompt_get ?elicitation ~timeout_ms client ~name ~args =
  ignore elicitation;
  Mwlog.add
    (Printf.sprintf "remote.prompt_get %s name=%s timeout=%d args=%s"
       client.name name timeout_ms
       (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) args)));
  pop client.attempt.prompt_get_q (Error (Rpc "unscripted prompt_get"))

let resources_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "remote.resources_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.resources_q (Error (Rpc "unscripted resources_list"))

let resource_templates_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "remote.templates_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.templates_q (Error (Rpc "unscripted templates_list"))

let read_resource ?elicitation ~timeout_ms client ~uri =
  ignore elicitation;
  Mwlog.add
    (Printf.sprintf "remote.read_resource %s uri=%s timeout=%d" client.name uri
       timeout_ms);
  pop client.attempt.read_resource_q (Error (Rpc "unscripted read_resource"))

let skills_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "remote.skills_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.skills_q (Error (Rpc "unscripted skills_list"))

let skills_get ~timeout_ms client ~uri =
  Mwlog.add
    (Printf.sprintf "remote.skills_get %s uri=%s timeout=%d" client.name uri
       timeout_ms);
  pop client.attempt.skills_get_q (Error (Rpc "unscripted skills_get"))

let skills_read ~timeout_ms client (skill : Mcp.skill) ?ref () =
  Mwlog.add
    (Printf.sprintf "remote.skills_read %s uri=%s ref=%s timeout=%d" client.name
       skill.uri
       (Option.value ref ~default:"-")
       timeout_ms);
  pop client.attempt.skills_read_q (Error (`Failed "unscripted skills_read"))

let events_list ~timeout_ms client =
  Mwlog.add
    (Printf.sprintf "remote.events_list %s timeout=%d" client.name timeout_ms);
  pop client.attempt.events_list_q (Error (Rpc "unscripted events_list"))

let events_stream ~timeout_ms client ~name ?arguments ?cursor ?max_age_ms
    ~on_message () =
  Mwlog.add
    (Printf.sprintf
       "remote.events_stream %s name=%s timeout=%d args=%s cursor=%s \
        max_age=%s"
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
  let messages, result = pop client.attempt.events_stream_q ([], Error (Mcp.Event_failed "unscripted events_stream")) in
  List.iter on_message messages;
  result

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
