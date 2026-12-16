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
   broken server does not hold back the others. Prompts are listed
   on connect and refreshed after notifications/prompts/list_changed
   (connection.ts refreshPrompts; the synchronous registry marks the
   list stale and relists on the next prompts read instead of in a
   background fiber), resources are read on demand as a catalog
   (templates failing list empty), and elicitation/create asks the
   injected form handler with index.ts field mapping. Identity
   sign-in registers through identity_wire.ml (oidc identities share
   their sign-in under the server's mcp_ integration). Pooling and
   the 2026-07-28 protocol revision are not implemented. *)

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
   signs in through an identity (index.ts register: an oidc
   identity registers its shared sign-in under the server's mcp_
   integration; a command/unknown identity registers nothing). *)
let oauth_capable = function
  | Mcp.Remote remote ->
      remote.oauth <> Mcp.Oauth_disabled && remote.identity = None
  | Mcp.Local _ -> false

let server_integration_id ?(identities = []) name = function
  | Mcp.Remote remote -> (
      match remote.identity with
      | Some identity -> (
          match List.assoc_opt identity identities with
          | Some (Identity.Oidc _) ->
              Some (integration_id ~name ~url:remote.url)
          | _ -> None)
      | None ->
          if oauth_capable (Mcp.Remote remote) then
            Some (integration_id ~name ~url:remote.url)
          else None)
  | Mcp.Local _ -> None

(* mcp/oauth.ts identityProvider: token read as the connection
   goes; a refused token ends in the sign-in-again wording. *)
let identity_provider (service : Identity.service) ~server ~identity :
    Mcp_remote.auth_provider =
  let refused = ref None in
  {
    Mcp_remote.token =
      (fun () ->
        match service.token identity with
        | Ok token ->
            refused := None;
            Some token
        | Error error ->
            refused := Some (Identity.error_message error);
            None);
    on_unauthorized =
      (fun _ ->
        match !refused with
        | Some message -> Error message
        | None ->
            let name =
              match service.get identity with
              | Some info -> Identity.name_of info
              | None -> identity
            in
            Error
              (Printf.sprintf
                 "MCP server \"%s\" refused the %s token. Sign in to %s \
                  again in /connect."
                 server name name));
  }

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
  mutable prompts : Mcp.prompt list;
  mutable prompts_stale : bool;
  mutable connection : connection option;
  mutable credential_id : string option;
}

(* Where a server's credentials live (index.ts credentialsOf): its
   identity's integration for an identity server, else its own. *)
let credentials_integration server =
  match server.config with
  | Mcp.Remote { identity = Some identity; _ } ->
      Some (Identity.integration_id identity)
  | _ -> server.integration_id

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
  (* forms.ask seam: elicitation is only advertised when a form
     handler is injected (index.ts always has the Form service). *)
  elicitation_ask : (Mcp.form_request -> Mcp.form_state) option;
  elicitation_reply : (string -> unit) option;
  mutable form_counter : int;
  url_elicitations : (string, string) Hashtbl.t;
  mutable changed_events : (string * string) list;
  identity_service : Identity.service option;
  identities : (string * Identity.info) list;
  servers : server_state list;
}

let create ~directory ?(version = "unknown") ~credentials
    ?(refresh_send = fun _ -> Error "no refresh transport")
    ?elicitation_ask ?elicitation_reply ?identity_service
    ?(identities = []) (config : Mcp.config) =
  {
    directory;
    version;
    global_timeout = config.timeout;
    credentials;
    refresh_send;
    elicitation_ask;
    elicitation_reply;
    form_counter = 0;
    url_elicitations = Hashtbl.create 8;
    changed_events = [];
    identity_service;
    identities;
    servers =
      List.map
        (fun (name, server) ->
          {
            name;
            config = server;
            integration_id = server_integration_id ~identities name server;
            status =
              (if Mcp.server_disabled server then Mcp.Disabled else Mcp.Pending);
            title = None;
            tools = [];
            prompts = [];
            prompts_stale = false;
            connection = None;
            credential_id = None;
          })
        config.servers;
  }

let of_config ~directory ?version ~credentials ?refresh_send ?elicitation_ask
    ?elicitation_reply ?identity_service ?identities config =
  create ~directory ?version ~credentials ?refresh_send ?elicitation_ask
    ?elicitation_reply ?identity_service ?identities (Mcp.of_config config)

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
  match (server.config, registry.identity_service) with
  | Mcp.Remote { identity = Some identity; _ }, Some service ->
      identity_provider service ~server:server.name ~identity
  | _ -> (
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
      })

let close_connection = function
  | Local_client client -> Mcp.close client
  | Remote_client client -> Mcp_remote.close client

(* index.ts elicitation handler over the injected form ask: URL
   forms are remembered by server + elicitationID so the legacy
   completion notification replies {elicitation: true}. *)
let elicitation_handler registry =
  Option.map
    (fun ask ->
      {
        Mcp.ask =
          (fun request ->
            (match
               ( request.Mcp.id,
                 Json.find "elicitationID" request.metadata,
                 Json.find "server" request.metadata )
             with
            | Some form_id, Some (Json.String elicitation_id),
              Some (Json.String server) ->
                Hashtbl.replace registry.url_elicitations
                  (server ^ "\x00" ^ elicitation_id) form_id
            | _ -> ());
            let state = ask request in
            (match
               ( Json.find "elicitationID" request.metadata,
                 Json.find "server" request.metadata )
             with
            | Some (Json.String elicitation_id), Some (Json.String server) ->
                Hashtbl.remove registry.url_elicitations
                  (server ^ "\x00" ^ elicitation_id)
            | _ -> ());
            state);
        complete =
          (fun ~server ~elicitation_id ->
            match
              Hashtbl.find_opt registry.url_elicitations
                (server ^ "\x00" ^ elicitation_id)
            with
            | Some form_id ->
                Option.iter (fun reply -> reply form_id)
                  registry.elicitation_reply
            | None -> ());
        new_form_id =
          (fun () ->
            registry.form_counter <- registry.form_counter + 1;
            "frm_mcp" ^ string_of_int registry.form_counter);
      })
    registry.elicitation_ask

let record_changed registry kind server =
  registry.changed_events <- registry.changed_events @ [ (kind, server) ]

let disconnect server =
  (match server.connection with
   | Some connection -> close_connection connection
   | None -> ());
  server.connection <- None;
  server.tools <- [];
  server.prompts <- [];
  server.prompts_stale <- false;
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
    let on_prompts_changed () =
      server.prompts_stale <- true;
      record_changed registry "mcp.prompts.changed" server.name
    in
    let on_resources_changed () =
      record_changed registry "mcp.resources.changed" server.name
    in
    let elicitation = elicitation_handler registry in
    (* connection.ts refreshPrompts after connected: a failed list
       keeps the empty list, never fails the connection. *)
    let load_prompts connection =
      let timeout =
        catalog_timeout
          (match server.config with
           | Mcp.Local local -> local.timeout
           | Mcp.Remote remote -> remote.timeout)
      in
      let result =
        match connection with
        | Local_client client -> Mcp.prompts_list ~timeout_ms:timeout client
        | Remote_client client ->
            Result.map_error Mcp_remote.error_to_string
              (Mcp_remote.prompts_list ~timeout_ms:timeout client)
      in
      server.prompts <- Result.value ~default:[] result;
      server.prompts_stale <- false;
      record_changed registry "mcp.prompts.changed" server.name
    in
    let finish connection title tools_result =
      match tools_result with
      | Ok tools ->
          server.connection <- Some connection;
          server.title <- title;
          server.tools <- tools;
          server.status <- Mcp.Connected;
          load_prompts connection;
          Ok ()
      | Error message ->
          close_connection connection;
          server.status <- Mcp.Failed message;
          Error message
    in
    match server.config with
    | Mcp.Local local -> (
        match
          Mcp.connect_local ~version:registry.version ?elicitation
            ~on_prompts_changed ~on_resources_changed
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
          (match credentials_integration server with
           | Some integration_id ->
               Option.map
                 (fun entry -> entry.Credential.id)
                 (latest_credential registry integration_id)
           | None -> None);
        match
          Mcp_remote.connect_remote ~version:registry.version
            ~provider:(auth_provider registry server) ?elicitation
            ~on_prompts_changed ~on_resources_changed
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
        codemode = Tool_loop.Codemode;
        namespace = None;
        leaf_name = effective_name tool;
        idempotent = false;
        pinned = false;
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
      match credentials_integration server with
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
                 | Mcp.Remote { identity = Some identity; _ } ->
                     "identity:" ^ identity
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
      match credentials_integration server with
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

(* ---------- prompts / resources service (index.ts Interface) ---------- *)

let not_found name = "MCP server not found: " ^ name

let timeouts registry server =
  let server_timeout =
    match server.config with
    | Mcp.Local local -> local.timeout
    | Mcp.Remote remote -> remote.timeout
  in
  Mcp.resolve_timeout registry.global_timeout server_timeout

let catalog_timeout registry server =
  Option.value ~default:Mcp.default_catalog_timeout
    (timeouts registry server).catalog

let execution_timeout registry server =
  Option.value ~default:Mcp.default_execution_timeout
    (timeouts registry server).execution

let refresh_prompts registry server =
  match server.connection with
  | None -> ()
  | Some connection ->
      let timeout = catalog_timeout registry server in
      let result =
        match connection with
        | Local_client client -> Mcp.prompts_list ~timeout_ms:timeout client
        | Remote_client client ->
            Result.map_error Mcp_remote.error_to_string
              (Mcp_remote.prompts_list ~timeout_ms:timeout client)
      in
      (match result with
       | Ok prompts -> server.prompts <- prompts
       | Error _ -> ());
      server.prompts_stale <- false

(* MCP.prompts: every connected server's listed prompts, sorted by
   server then name. A list-changed notification relists first. *)
let prompts registry =
  List.iter
    (fun server -> if server.prompts_stale then refresh_prompts registry server)
    registry.servers;
  List.concat_map (fun server -> server.prompts) registry.servers
  |> List.sort (fun (a : Mcp.prompt) (b : Mcp.prompt) ->
         match String.compare a.server b.server with
         | 0 -> String.compare a.name b.name
         | order -> order)

(* MCP.prompt: unknown server is NotFound, a known but unconnected
   server resolves to None. *)
let prompt registry ~server ~name ~args =
  match find registry server with
  | None -> Error (not_found server)
  | Some entry -> (
      match entry.connection with
      | None -> Ok None
      | Some connection ->
          let timeout = execution_timeout registry entry in
          let result =
            match connection with
            | Local_client client ->
                Mcp.prompt_get ~timeout_ms:timeout client ~name ~args
            | Remote_client client ->
                Result.map_error Mcp_remote.error_to_string
                  (Mcp_remote.prompt_get ~timeout_ms:timeout client ~name ~args)
          in
          Result.map Option.some result)

type resource_catalog = {
  resources : Mcp.resource list;
  templates : Mcp.resource_template list;
}

let empty_catalog = { resources = []; templates = [] }

let sort_catalog catalog =
  {
    resources =
      List.sort
        (fun (a : Mcp.resource) (b : Mcp.resource) ->
          match String.compare a.server b.server with
          | 0 -> (
              match String.compare a.name b.name with
              | 0 -> String.compare a.uri b.uri
              | order -> order)
          | order -> order)
        catalog.resources;
    templates =
      List.sort
        (fun (a : Mcp.resource_template) (b : Mcp.resource_template) ->
          match String.compare a.server b.server with
          | 0 -> (
              match String.compare a.name b.name with
              | 0 -> String.compare a.uri_template b.uri_template
              | order -> order)
          | order -> order)
        catalog.templates;
  }

(* connection.ts readCatalog: resources and templates together,
   templates failing lists empty (some servers declare resources
   without implementing template listing). *)
let catalog_of registry entry connection =
  let timeout = catalog_timeout registry entry in
  let resources, templates =
    match connection with
    | Local_client client ->
        ( Mcp.resources_list ~timeout_ms:timeout client,
          Result.value ~default:[]
            (Mcp.resource_templates_list ~timeout_ms:timeout client) )
    | Remote_client client ->
        ( Result.map_error Mcp_remote.error_to_string
            (Mcp_remote.resources_list ~timeout_ms:timeout client),
          Result.value ~default:[]
            (Mcp_remote.resource_templates_list ~timeout_ms:timeout client) )
  in
  Result.map (fun resources -> sort_catalog { resources; templates }) resources

(* MCP.resources: unknown server is NotFound, unconnected is the
   empty catalog. *)
let resources registry ~server =
  match find registry server with
  | None -> Error (not_found server)
  | Some entry -> (
      match entry.connection with
      | None -> Ok empty_catalog
      | Some connection -> catalog_of registry entry connection)

(* MCP.resourceCatalog: every connected server, a failing catalog
   reads empty, merged and sorted. *)
let resource_catalog registry =
  registry.servers
  |> List.concat_map (fun entry ->
         match entry.connection with
         | None -> []
         | Some connection -> (
             match catalog_of registry entry connection with
             | Ok catalog -> [ catalog ]
             | Error _ -> []))
  |> List.fold_left
       (fun acc catalog ->
         {
           resources = acc.resources @ catalog.resources;
           templates = acc.templates @ catalog.templates;
         })
       empty_catalog
  |> sort_catalog

(* MCP.readResource: unknown server is NotFound, unconnected or
   resources unadvertised resolves to None. *)
let read_resource registry ~server ~uri =
  match find registry server with
  | None -> Error (not_found server)
  | Some entry -> (
      match entry.connection with
      | None -> Ok None
      | Some connection ->
          let timeout = execution_timeout registry entry in
          (match connection with
           | Local_client client -> Mcp.read_resource ~timeout_ms:timeout client ~uri
           | Remote_client client ->
               Result.map_error Mcp_remote.error_to_string
                 (Mcp_remote.read_resource ~timeout_ms:timeout client ~uri)))

(* schema/mcp.ts Resource / ResourceTemplate / ResourceContent. *)
let resource_json (resource : Mcp.resource) =
  Json.Object
    ([
       ("server", Json.String resource.server);
       ("name", Json.String resource.name);
       ("uri", Json.String resource.uri);
     ]
    @ (match resource.description with
       | Some text -> [ ("description", Json.String text) ]
       | None -> [])
    @
    match resource.mime_type with
    | Some text -> [ ("mimeType", Json.String text) ]
    | None -> [])

let resource_template_json (template : Mcp.resource_template) =
  Json.Object
    ([
       ("server", Json.String template.server);
       ("name", Json.String template.name);
       ("uriTemplate", Json.String template.uri_template);
     ]
    @ (match template.description with
       | Some text -> [ ("description", Json.String text) ]
       | None -> [])
    @
    match template.mime_type with
    | Some text -> [ ("mimeType", Json.String text) ]
    | None -> [])

let catalog_json catalog =
  Json.Object
    [
      ("resources", Json.Array (List.map resource_json catalog.resources));
      ("templates", Json.Array (List.map resource_template_json catalog.templates));
    ]

let resource_content_json (content : Mcp.resource_content) =
  let part_json = function
    | Mcp.Resource_text { uri; text; mime_type; meta } ->
        Json.Object
          ([
             ("type", Json.String "text");
             ("uri", Json.String uri);
             ("text", Json.String text);
           ]
          @ (match mime_type with
             | Some text -> [ ("mimeType", Json.String text) ]
             | None -> [])
          @ (match meta with Some meta -> [ ("_meta", meta) ] | None -> []))
    | Mcp.Resource_blob { uri; blob; mime_type; meta } ->
        Json.Object
          ([
             ("type", Json.String "blob");
             ("uri", Json.String uri);
             ("blob", Json.String blob);
           ]
          @ (match mime_type with
             | Some text -> [ ("mimeType", Json.String text) ]
             | None -> [])
          @ (match meta with Some meta -> [ ("_meta", meta) ] | None -> []))
  in
  Json.Object
    [
      ("server", Json.String content.server);
      ("uri", Json.String content.uri);
      ("contents", Json.Array (List.map part_json content.contents));
    ]

(* ---------- MCP prompt commands (plugin/command.ts) ---------- *)

let sanitize_command_part value =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_' || c = '-'
      then c
      else '_')
    value

let prompt_command_name (prompt : Mcp.prompt) =
  sanitize_command_part prompt.server ^ ":"
  ^ sanitize_command_part prompt.name

(* command.ts parseArguments: whitespace split keeping quoted
   strings and [Image N] placeholders whole, quotes trimmed. *)
let parse_arguments input =
  let length = String.length input in
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let image_placeholder start =
    let prefix = "[image" in
    let rec matches index =
      index >= String.length prefix
      || (start + index < length
          && Char.lowercase_ascii input.[start + index] = prefix.[index]
          && matches (index + 1))
    in
    if not (matches 0) then None
    else
      let index = ref (start + String.length prefix) in
      let spaces = ref 0 in
      while !index < length && is_space input.[!index] do
        incr spaces;
        incr index
      done;
      let digits = ref 0 in
      while
        !index < length && input.[!index] >= '0' && input.[!index] <= '9'
      do
        incr digits;
        incr index
      done;
      if !spaces > 0 && !digits > 0 && !index < length && input.[!index] = ']'
      then Some (!index + 1)
      else None
  in
  let trim_quotes token =
    let length = String.length token in
    let start = if length > 0 && (token.[0] = '"' || token.[0] = '\'') then 1 else 0 in
    let stop =
      if length > start && (token.[length - 1] = '"' || token.[length - 1] = '\'')
      then length - 1
      else length
    in
    String.sub token start (stop - start)
  in
  let rec scan index acc =
    if index >= length then List.rev acc
    else if is_space input.[index] then scan (index + 1) acc
    else
      match image_placeholder index with
      | Some stop ->
          scan stop (trim_quotes (String.sub input index (stop - index)) :: acc)
      | None ->
          let stop =
            if input.[index] = '"' || input.[index] = '\'' then
              let quote = input.[index] in
              let rec close j =
                if j >= length then length
                else if input.[j] = quote then j + 1
                else close (j + 1)
              in
              close (index + 1)
            else
              let rec word j =
                if j >= length || is_space input.[j] || input.[j] = '"'
                   || input.[j] = '\''
                then j
                else word (j + 1)
              in
              word index
          in
          scan stop (trim_quotes (String.sub input index (stop - index)) :: acc)
  in
  scan 0 []

(* plugin/command.ts MCP prompt execute: positional arguments map
   onto the declared arguments, missing required ones fail with
   usage, optional leftovers are omitted, the result messages join
   by newline and trim. *)
let execute_prompt_command registry (entry : Mcp.prompt) input =
  let name = prompt_command_name entry in
  let args = parse_arguments input in
  let declared = entry.arguments in
  let missing =
    List.filteri
      (fun index (argument : Mcp.prompt_argument) ->
        argument.required = Some true && List.nth_opt args index = None)
      declared
  in
  if missing <> [] then
    Error
      (Printf.sprintf "/%s needs %s. Usage: /%s %s" name
         (String.concat ", "
            (List.map (fun (a : Mcp.prompt_argument) -> a.name) missing))
         name
         (String.concat " "
            (List.map
               (fun (a : Mcp.prompt_argument) ->
                 if a.required = Some true then "<" ^ a.name ^ ">"
                 else "[" ^ a.name ^ "]")
               declared)))
  else
    let supplied =
      List.filter_map
        (fun (index, (argument : Mcp.prompt_argument)) ->
          Option.map
            (fun value -> (argument.name, value))
            (List.nth_opt args index))
        (List.mapi (fun index argument -> (index, argument)) declared)
    in
    match prompt registry ~server:entry.server ~name:entry.name ~args:supplied with
    | Error message ->
        Error
          (Printf.sprintf "MCP prompt %s:%s failed: %s" entry.server
             entry.name message)
    | Ok None ->
        Error (Printf.sprintf "MCP prompt not found: %s:%s" entry.server entry.name)
    | Ok (Some result) ->
        Ok
          (result.messages
          |> List.map (fun (message : Mcp.prompt_message) ->
                 Mcp.prompt_message_text message.content)
          |> String.concat "\n" |> String.trim)
