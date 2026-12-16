(* MCP wiring: connect the servers from config (stdio local and
   streamable-HTTP remote), register their tools for the tool loop
   and the provider request, and drive the mcp auth / logout
   command logic, mirroring opencode:
   - core/src/mcp/index.ts: every remote server whose oauth is not
     disabled (and which does not sign in through an identity)
     registers as an OAuth integration keyed by
     "mcp_" + sha1(name ^ "\0" ^ url).hex[0..16], method id the
     same suffix; the credential a start connects with is the
     integration's latest row; a connection never starts a login,
     a 401 refreshes once and otherwise ends in needs_auth.
   - core/src/tool/mcp.ts: tool name is the normalized
     server_tool effective name, permission action is that name
     with resources/save ["*"], isError results fail with the
     joined text / structured content / "MCP tool returned an
     error" (already in Mcp.execute_tool for stdio; mirrored here
     for remote).
   - cli/src/commands/handlers/mcp/auth.ts + logout.ts +
     resolve.ts: resolve through the server-owned integrationID,
     choices only for OAuth-capable servers, re-auth replaces the
     previous credential rows after the new one is stored, logout
     removes every credential row for the integration.

   The registry is synchronous: connect_all walks the configured
   servers in config order and records each outcome as a status
   instead of failing the whole set, like the original where one
   broken server does not hold back the others. Pooling, the
   2026-07-28 protocol, prompts/resources, elicitation and
   identity sign-in are later sections. *)

(* ---------- SHA-1 (integration id suffix) ---------- *)

let sha1_hex text =
  let ( &&& ) = Int32.logand in
  let ( ||| ) = Int32.logor in
  let ( ^^^ ) = Int32.logxor in
  let ( <<< ) value bits =
    Int32.logor (Int32.shift_left value bits)
      (Int32.shift_right_logical value (32 - bits))
  in
  let length = String.length text in
  let bit_length = Int64.mul (Int64.of_int length) 8L in
  let padded_length =
    let after_one = length + 1 in
    let rem = after_one mod 64 in
    after_one + (if rem <= 56 then 56 - rem else 120 - rem) + 8
  in
  let message = Bytes.make padded_length '\x00' in
  Bytes.blit_string text 0 message 0 length;
  Bytes.set message length '\x80';
  for i = 0 to 7 do
    Bytes.set message
      (padded_length - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical bit_length (i * 8)) 0xffL)))
  done;
  let h =
    [|
      0x67452301l; 0xefcdab89l; 0x98badcfel; 0x10325476l; 0xc3d2e1f0l;
    |]
  in
  let w = Array.make 80 0l in
  let byte offset = Char.code (Bytes.get message offset) in
  for chunk = 0 to padded_length / 64 - 1 do
    let base = chunk * 64 in
    for i = 0 to 15 do
      let offset = base + (i * 4) in
      w.(i) <-
        Int32.of_int
          ((byte offset lsl 24)
          lor (byte (offset + 1) lsl 16)
          lor (byte (offset + 2) lsl 8)
          lor byte (offset + 3))
    done;
    for i = 16 to 79 do
      w.(i) <- (w.(i - 3) ^^^ w.(i - 8) ^^^ w.(i - 14) ^^^ w.(i - 16)) <<< 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ((!b &&& !c) ||| (Int32.lognot !b &&& !d), 0x5a827999l)
        else if i < 40 then (!b ^^^ !c ^^^ !d, 0x6ed9eba1l)
        else if i < 60 then
          ((!b &&& !c) ||| (!b &&& !d) ||| (!c &&& !d), 0x8f1bbcdcl)
        else (!b ^^^ !c ^^^ !d, 0xca62c1d6l)
      in
      let temp =
        Int32.add
          (Int32.add
             (Int32.add (!a <<< 5) f)
             (Int32.add !e k))
          w.(i)
      in
      e := !d;
      d := !c;
      c := !b <<< 30;
      b := !a;
      a := temp
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e
  done;
  let buffer = Buffer.create 40 in
  Array.iter (fun value -> Printf.bprintf buffer "%08lx" value) h;
  Buffer.contents buffer

(* index.ts register(): name + NUL + url, so two names for one url
   are distinct logical servers with distinct credential rows. *)
let integration_id ~name ~url =
  "mcp_" ^ String.sub (sha1_hex (name ^ "\x00" ^ url)) 0 16

let method_id ~name ~url = integration_id ~name ~url

(* A remote server is OAuth-capable unless oauth is disabled or it
   signs in through an identity (identity sign-in is not wired
   here, so such servers connect anonymously / by header). *)
let oauth_capable = function
  | Mcp.Remote remote ->
      remote.oauth <> Mcp.Oauth_disabled && remote.identity = None
  | Mcp.Local _ -> false

let server_integration_id name = function
  | Mcp.Remote remote when oauth_capable (Mcp.Remote remote) ->
      Some (integration_id ~name ~url:remote.url)
  | _ -> None

(* ---------- registry ---------- *)

type connection =
  | Local_client of Mcp.client
  | Remote_client of Mcp_remote.client

type server_state = {
  name : string;
  config : Mcp.server_config;
  integration_id : string option;
  mutable status : Mcp.status;
  mutable title : string option;
  mutable tools : Mcp.tool list;
  mutable connection : connection option;
  mutable credential_id : string option;
}

type t = {
  directory : string;
  version : string;
  global_timeout : Mcp.timeout option;
  credentials : Credential.store;
  (* Sends one OAuth refresh form request; injected so tests mock
     the token endpoint. Default is anonymous failure: no refresh
     transport is wired by default, a 401 then ends in needs_auth
     exactly like a server with no refresh token. *)
  refresh_send :
    Oauth_refresh.token_request -> (int * string, string) result;
  servers : server_state list;
}

let create ~directory ?(version = "unknown") ~credentials
    ?(refresh_send = fun _ -> Error "no refresh transport") (config : Mcp.config) =
  {
    directory;
    version;
    global_timeout = config.timeout;
    credentials;
    refresh_send;
    servers =
      List.map
        (fun (name, server) ->
          {
            name;
            config = server;
            integration_id = server_integration_id name server;
            status =
              (if Mcp.server_disabled server then Mcp.Disabled else Mcp.Pending);
            title = None;
            tools = [];
            connection = None;
            credential_id = None;
          })
        config.servers;
  }

let of_config ~directory ?version ~credentials ?refresh_send config =
  create ~directory ?version ~credentials ?refresh_send (Mcp.of_config config)

let find registry name =
  List.find_opt (fun server -> server.name = name) registry.servers

let statuses registry =
  List.map
    (fun server ->
      {
        Mcp.name = server.name;
        status = server.status;
        title = server.title;
      })
    registry.servers

let render_list registry = Mcp.render_list (statuses registry)

(* The credential a start connects with: the integration's latest
   row (credentials.list order, last wins). *)
let latest_credential registry integration_id =
  match Credential.list registry.credentials integration_id with
  | [] -> None
  | rows -> Some (List.nth rows (List.length rows - 1))

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

(* connectProvider: token() presents the stored access token,
   refreshing ahead of expiry when a refresh token and saved
   discovery exist; onUnauthorized refreshes once, a rejected
   refresh signs out (rows removed) and ends in needs_auth, a
   transient failure keeps the credential. *)
let auth_provider registry server =
  match server.integration_id with
  | None -> Mcp_remote.anonymous_provider
  | Some integration_id ->
      let spent = ref None in
      let refresh () =
        match latest_credential registry integration_id with
        | Some ({ Credential.value = Credential.OAuth _ as value; _ } as entry)
          -> (
            let client_id =
              match Mcp_remote.client_from_credential value with
              | Some client -> Some client.client_id
              | None -> (
                  match server.config with
                  | Mcp.Remote { oauth = Mcp.Oauth_config oauth; _ } ->
                      oauth.client_id
                  | _ -> None)
            in
            let token_url =
              match Mcp_remote.discovery_from_credential value with
              | Some discovery ->
                  Some (discovery.authorization_server ^ "/token")
              | None -> None
            in
            match (client_id, token_url) with
            | Some client_id, Some url -> (
                match
                  Oauth_refresh.refresh_via_endpoint ~url ~client_id
                    ~send:registry.refresh_send ~now_ms:(now_ms ()) value
                with
                | Ok refreshed ->
                    ignore
                      (Credential.update registry.credentials entry.id
                         ~value:refreshed ());
                    spent := None;
                    Ok ()
                | Error message -> Error message)
            | _ -> Error "no refresh token")
        | _ -> Error "no refresh token"
      in
      {
        Mcp_remote.token =
          (fun () ->
            match latest_credential registry integration_id with
            | Some { Credential.value; _ } -> (
                match
                  Mcp_remote.token_decision ~now_ms:(now_ms ())
                    ~spent:!spent (Some value)
                with
                | Mcp_remote.Present token -> token
                | Mcp_remote.Refresh_ahead -> (
                    (match value with
                     | Credential.OAuth { refresh; _ } -> spent := Some refresh
                     | _ -> ());
                    match refresh () with
                    | Ok () -> (
                        match latest_credential registry integration_id with
                        | Some
                            {
                              Credential.value =
                                Credential.OAuth { access; _ };
                              _;
                            } ->
                            Some access
                        | _ -> None)
                    | Error _ -> (
                        match value with
                        | Credential.OAuth { access; _ } -> Some access
                        | _ -> None))
                | Mcp_remote.Needs_login -> None)
            | None -> None);
        on_unauthorized =
          (fun _challenge ->
            let has_refresh =
              match latest_credential registry integration_id with
              | Some
                  {
                    Credential.value = Credential.OAuth { refresh; _ };
                    _;
                  } ->
                  refresh <> ""
              | _ -> false
            in
            let refresh_result =
              if has_refresh then refresh () else Error "no refresh token"
            in
            match
              Mcp_remote.unauthorized_outcome ~has_refresh ~refresh_result
            with
            | Mcp_remote.Retry_with_new_token -> Ok ()
            | Mcp_remote.Sign_out_and_needs_auth ->
                List.iter
                  (fun entry ->
                    ignore (Credential.remove registry.credentials entry.Credential.id))
                  (Credential.list registry.credentials integration_id);
                Error "needs_auth"
            | Mcp_remote.Keep_and_fail message -> Error message);
      }

let close_connection = function
  | Local_client client -> Mcp.close client
  | Remote_client client -> Mcp_remote.close client

let disconnect server =
  (match server.connection with
   | Some connection -> close_connection connection
   | None -> ());
  server.connection <- None;
  server.tools <- [];
  if server.status = Mcp.Connected then server.status <- Mcp.Pending

let close_all registry = List.iter disconnect registry.servers

(* One server: disabled stays disabled; local spawns stdio,
   remote connects with the credential provider; tools/list is
   part of becoming connected, its failure fails the server. *)
let connect registry server =
  disconnect server;
  if Mcp.server_disabled server.config then begin
    server.status <- Mcp.Disabled;
    Ok ()
  end
  else
    let codemode = Mcp.server_codemode server.config in
    let catalog_timeout timeout =
      Option.value ~default:Mcp.default_catalog_timeout
        (Mcp.resolve_timeout registry.global_timeout timeout).catalog
    in
    let finish connection title tools_result =
      match tools_result with
      | Ok tools ->
          server.connection <- Some connection;
          server.title <- title;
          server.tools <- tools;
          server.status <- Mcp.Connected;
          Ok ()
      | Error message ->
          close_connection connection;
          server.status <- Mcp.Failed message;
          Error message
    in
    match server.config with
    | Mcp.Local local -> (
        match
          Mcp.connect_local ~version:registry.version
            ~directory:registry.directory ~name:server.name
            ~global_timeout:registry.global_timeout local
        with
        | Error message ->
            server.status <- Mcp.Failed message;
            Error message
        | Ok client ->
            finish (Local_client client) (Mcp.server_title client)
              (Mcp.tools_list ~codemode
                 ~timeout_ms:(catalog_timeout local.timeout) client))
    | Mcp.Remote remote -> (
        server.credential_id <-
          (match server.integration_id with
           | Some integration_id ->
               Option.map
                 (fun entry -> entry.Credential.id)
                 (latest_credential registry integration_id)
           | None -> None);
        match
          Mcp_remote.connect_remote ~version:registry.version
            ~provider:(auth_provider registry server)
            ~directory:registry.directory ~name:server.name
            ~global_timeout:registry.global_timeout remote
        with
        | Error error ->
            server.status <- Mcp_remote.status_of_error error;
            Error (Mcp_remote.error_to_string error)
        | Ok client -> (
            match
              Mcp_remote.tools_list ~codemode
                ~timeout_ms:(catalog_timeout remote.timeout) client
            with
            | Ok tools ->
                finish (Remote_client client)
                  (Mcp_remote.server_title client) (Ok tools)
            | Error error ->
                finish (Remote_client client) None
                  (Error (Mcp_remote.error_to_string error))
                |> Result.map_error (fun message ->
                       server.status <- Mcp_remote.status_of_error error;
                       message)))

(* Every configured server, in config order; one failure is a
   status, not a stop. Returns the statuses for mcp list. *)
let connect_all registry =
  List.iter (fun server -> ignore (connect registry server)) registry.servers;
  statuses registry

let connect_one registry name =
  match find registry name with
  | None -> Error (Mcp_remote.auth_not_found name)
  | Some server -> connect registry server

(* ---------- tools for the loop and the provider ---------- *)

let all_tools registry =
  List.concat_map (fun server -> server.tools) registry.servers

let effective_name (tool : Mcp.tool) = Mcp.tool_name tool.server tool.name

let find_tool registry name =
  List.find_opt (fun tool -> effective_name tool = name) (all_tools registry)

(* Tool_loop registry shape: permission action is the effective
   name itself. *)
let definitions registry : Tool_loop.definition list =
  List.map
    (fun tool ->
      {
        Tool_loop.name = effective_name tool;
        id = "mcp." ^ tool.server ^ "." ^ tool.name;
        description = Option.value ~default:"" tool.description;
        permission_action = effective_name tool;
      })
    (all_tools registry)

let rec message_json_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool value -> Message.Bool value
  | Json.Number text -> (
      match int_of_string_opt text with
      | Some value -> Message.Int value
      | None -> (
          match float_of_string_opt text with
          | Some value -> Message.Float value
          | None -> Message.String text))
  | Json.String text -> Message.String text
  | Json.Array items -> Message.Array (List.map message_json_of_json items)
  | Json.Object fields ->
      Message.Object
        (List.map (fun (key, value) -> (key, message_json_of_json value)) fields)

let rec json_of_message_json = function
  | Message.Null -> Json.Null
  | Message.Bool value -> Json.Bool value
  | Message.Int value -> Json.Number (string_of_int value)
  | Message.Float value -> Json.Number (Printf.sprintf "%g" value)
  | Message.String text -> Json.String text
  | Message.Array items -> Json.Array (List.map json_of_message_json items)
  | Message.Object fields ->
      Json.Object
        (List.map (fun (key, value) -> (key, json_of_message_json value)) fields)

(* Provider request tools, to append to Runner_provider's tools. *)
let provider_tools registry : Provider_openai.tool list =
  List.map
    (fun tool ->
      {
        Provider_openai.name = effective_name tool;
        description = Option.value ~default:"" tool.description;
        input_schema = message_json_of_json tool.input_schema;
      })
    (all_tools registry)

(* ---------- executing one MCP call in the tool loop ---------- *)

let content_of_result (result : Mcp.call_result) : Message.tool_content list =
  List.map
    (function
      | Mcp.Text text -> Message.ToolText { text }
      | Mcp.Media { data; mime_type; uri } ->
          Message.ToolFile
            {
              uri =
                Option.value uri
                  ~default:("data:" ^ mime_type ^ ";base64," ^ data);
              mime = mime_type;
              name = None;
            })
    result.content

let error_message_of_result (result : Mcp.call_result) =
  let text =
    result.content
    |> List.filter_map (function Mcp.Text text -> Some text | Mcp.Media _ -> None)
    |> String.concat "\n"
    |> String.trim
  in
  match result.structured with
  | Some structured when text = "" -> Json.to_string structured
  | _ -> if text = "" then "MCP tool returned an error" else text

(* Dispatch for Tool_loop.execute_call's unknown names: returns
   None when the name is not a connected MCP tool, so the caller
   falls through to its own unknown-tool settlement. Permission
   goes through Tool_loop.authorize, so deny/ask/decline settle
   exactly like the built-in tools. *)
let execute registry context (call : Tool_loop.call) =
  match find_tool registry call.name with
  | None -> None
  | Some tool -> (
      match find registry tool.server with
      | Some ({ connection = Some connection; _ } as server) ->
          let settled =
            try
              if call.provider_executed then
                Tool_loop.settle call (Tool_loop.Failed Tool_loop.result_missing)
              else if
                context.Tool_loop.last_step
                && Some call.name <> context.ends_turn_tool
              then
                Tool_loop.failed call "tool.execution"
                  "Tools are disabled on the last step."
              else begin
                ignore
                  (Tool_loop.authorize context call
                     ~action:(effective_name tool) ~resources:[ "*" ]
                     ~save:(Some [ "*" ]));
                let timeout =
                  let server_timeout =
                    match server.config with
                    | Mcp.Local local -> local.timeout
                    | Mcp.Remote remote -> remote.timeout
                  in
                  Option.value ~default:Mcp.default_execution_timeout
                    (Mcp.resolve_timeout registry.global_timeout server_timeout)
                      .execution
                in
                let arguments = Some (json_of_message_json call.input) in
                let result =
                  match connection with
                  | Local_client client ->
                      Mcp.tools_call ~session_id:context.session_id
                        ~timeout_ms:timeout client ~name:tool.name ~arguments
                  | Remote_client client -> (
                      match
                        Mcp_remote.tools_call ~session_id:context.session_id
                          ~timeout_ms:timeout client ~name:tool.name ~arguments
                      with
                      | Ok result -> Ok result
                      | Error error ->
                          (match error with
                           | Mcp_remote.Needs_auth _ ->
                               server.status <-
                                 Mcp_remote.status_of_error error
                           | _ -> ());
                          Error (Mcp_remote.error_to_string error))
                in
                match result with
                | Error message -> Tool_loop.failed call "tool.execution" message
                | Ok result ->
                    if result.is_error then
                      Tool_loop.failed call "tool.execution"
                        (error_message_of_result result)
                    else
                      Tool_loop.settle call
                        (Tool_loop.Completed
                           {
                             content = content_of_result result;
                             metadata =
                               Option.map
                                 (fun meta ->
                                   match message_json_of_json meta with
                                   | Message.Object fields -> fields
                                   | _ -> [])
                                 result.meta;
                             output =
                               Option.map message_json_of_json result.structured;
                           })
              end
            with
            | Tool_loop.Blocked_call blocked ->
                Tool_loop.failed call "permission.rejected"
                  (Permission.blocked_message blocked)
            | Tool_loop.Corrected_call feedback ->
                Tool_loop.failed call "permission.rejected" feedback
            | Tool_loop.Declined_call -> Tool_loop.settle call Tool_loop.Declined
            | exn -> Tool_loop.failed call "tool.execution" (Printexc.to_string exn)
          in
          Some settled
      | _ -> None)

(* execute_calls with MCP dispatch ahead of the built-ins, keeping
   the decline-stops-the-step settlement. *)
let execute_calls registry context calls =
  let rec go declined acc = function
    | [] -> List.rev acc
    | call :: rest ->
        if declined then
          go true
            (Tool_loop.settle call (Tool_loop.Failed Tool_loop.tools_interrupted)
             :: acc)
            rest
        else
          let settled =
            match execute registry context call with
            | Some settled -> settled
            | None -> Tool_loop.execute_call context call
          in
          go (settled.outcome = Tool_loop.Declined) (settled :: acc) rest
  in
  go false [] calls

(* ---------- mcp auth / logout command logic ---------- *)

type auth_plan = {
  server : server_state;
  integration_id : string;
  method_id : string;
  (* auth.ts: expired credentials warn and re-authenticate
     directly; valid ones ask first on a TTY. *)
  warning : string option;
  confirm : string option;
  previous : Credential.entry list;
}

(* Choices for the picker: OAuth-capable servers only, sorted by
   label then integration id, connected when a credential row
   exists. *)
let auth_choices registry =
  Mcp_remote.auth_choices
    (List.filter_map
       (fun server ->
         Option.map
           (fun integration_id ->
             ( server.name,
               integration_id,
               true,
               ( server.status,
                 Credential.list registry.credentials integration_id <> [] ) ))
           server.integration_id)
       registry.servers)

let plan_auth ?(interactive = true) registry name =
  match find registry name with
  | None -> Error (Mcp_remote.auth_not_found name)
  | Some server -> (
      match server.integration_id with
      | None -> Error (Mcp_remote.auth_not_oauth_capable name)
      | Some integration_id ->
          let previous = Credential.list registry.credentials integration_id in
          let warning, confirm =
            if previous = [] then (None, None)
            else
              match server.status with
              | Mcp.Needs_auth _ -> (Some (Mcp_remote.auth_expired name), None)
              | _ ->
                  if interactive then
                    (None, Some (Mcp_remote.auth_already_valid name))
                  else (None, None)
          in
          Ok
            {
              server;
              integration_id;
              method_id =
                (match server.config with
                 | Mcp.Remote remote -> method_id ~name ~url:remote.url
                 | Mcp.Local _ -> integration_id);
              warning;
              confirm;
              previous;
            })

(* auth with no name: non-interactive refuses, no choices prints
   the example config, otherwise the picker decides. *)
type auth_start =
  | Auth_no_servers of string
  | Auth_pick of Mcp_remote.auth_choice list
  | Auth_plan of auth_plan

let start_auth ?(interactive = true) registry = function
  | Some name ->
      Result.map (fun plan -> Auth_plan plan) (plan_auth ~interactive registry name)
  | None ->
      if not interactive then Error Mcp_remote.auth_pass_name
      else
        match auth_choices registry with
        | [] ->
            Ok
              (Auth_no_servers
                 (Mcp_remote.auth_no_servers ^ "\n"
                 ^ Mcp_remote.auth_example_info))
        | choices -> Ok (Auth_pick choices)

(* Re-auth replaces the previous sign-in: the new credential keeps
   the active one's label and the old rows are removed only once
   it is stored, so a failed attempt keeps them. [authorize] is
   the injected OAuth flow (Mcp_remote.run_authorize over real
   discovery/registration/callback steps at the call site). *)
let complete_auth registry plan ~authorize =
  match authorize plan with
  | Error _ as error -> error
  | Ok value ->
      let label =
        match plan.previous with
        | first :: _ -> Some first.Credential.label
        | [] -> None
      in
      let entry =
        Credential.create registry.credentials ?label
          ~integration_id:plan.integration_id value
      in
      List.iter
        (fun previous ->
          ignore (Credential.remove registry.credentials previous.Credential.id))
        plan.previous;
      plan.server.credential_id <- Some entry.id;
      Ok entry

(* logout.ts: unknown server fails; a server with no integration
   or no credential rows reports none stored; otherwise every
   row is removed. *)
let logout registry name =
  match find registry name with
  | None -> Error (Mcp_remote.auth_not_found name)
  | Some server -> (
      match server.integration_id with
      | None -> Ok (Mcp_remote.logout_no_credentials name)
      | Some integration_id -> (
          match Credential.list registry.credentials integration_id with
          | [] -> Ok (Mcp_remote.logout_no_credentials name)
          | rows ->
              List.iter
                (fun entry ->
                  ignore (Credential.remove registry.credentials entry.Credential.id))
                rows;
              disconnect server;
              server.status <- Mcp.Pending;
              server.credential_id <- None;
              Ok (Mcp_remote.logout_removed name)))
