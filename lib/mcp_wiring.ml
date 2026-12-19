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
   (templates failing list empty), and elicitation/create asks
   through the Form state (or an injected handler) with index.ts
   field mapping. Identity sign-in registers through
   identity_wire.ml (oidc identities share their sign-in under the
   server's mcp_ integration). Pooling (pool.ts: shared slots with
   an outcome joiners wait on, elicitation raceAll across holders,
   endpointLoads for unshared remote handshakes), saved tool
   listings with prune (resilience.ts), the credential watcher
   (Credential.Event.Switched reconnect), and the 2026-07-28
   protocol revision are implemented. *)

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
  mutable shared : bool;
  mutable pool_key : string option;
  mutable instructions : string option;
  mutable skills : Mcp.skill list;
  (* Last listed tools/instructions/skills, kept across a drop or
     restart and seeded from the saved listing (resilience.ts). *)
  mutable retained : Mcp_resilience.retained option;
  (* Scheduled reconnect backoff (index.ts failed/revive): set on a
     failed start, cleared on connect; a request revives the server
     only once retry_at has passed. *)
  mutable retry : Mcp_resilience.retry option;
  (* entry.connected: a remote server that once connected treats a
     later 404/410 as a restart, not as gone. *)
  mutable ever_connected : bool;
  (* Serializes lifecycle operations per server (index.ts locks). *)
  lock : Mutex.t;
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
     handler is injected (index.ts always has the Form service).
     With a form state instead, the default ask registers the form
     there, where the TUI/server form routes list and settle it. *)
  elicitation_ask : (Mcp.form_request -> Mcp.form_state) option;
  elicitation_reply : (string -> unit) option;
  form_state : Session_deep.state option;
  (* Saved tool listings live in the kv table when a database is
     wired (resilience.ts); workspace_id keys them per workspace. *)
  kv_db : Sqlite_store.t option;
  workspace_id : string option;
  mutable form_counter : int;
  url_elicitations : (string, string) Hashtbl.t;
  mutable changed_events : (string * string) list;
  identity_service : Identity.service option;
  identities : (string * Identity.info) list;
  apps : bool;
  mutable started : bool;
  mutable servers : server_state list;
}

(* Form.Field JSON (schema form.ts), as the server form routes
   render it. *)
let form_field_json (field : Auth_login.form_field) =
  let opt name = function
    | Some value -> [ (name, Json.String value) ]
    | None -> []
  in
  let opt_num name format = function
    | Some value -> [ (name, Json.Number (format value)) ]
    | None -> []
  in
  Json.Object
    ([ ("key", Json.String field.key); ("type", Json.String field.field_type) ]
    @ opt "title" field.title
    @ opt "description" field.description
    @ (if field.required then [ ("required", Json.Bool true) ] else [])
    @ (if field.hidden then [ ("hidden", Json.Bool true) ] else [])
    @ (match field.when_ with
       | [] -> []
       | conditions ->
           [
             ( "when",
               Json.Array
                 (List.map
                    (fun (key, op, value) ->
                      Json.Object
                        [
                          ("key", Json.String key);
                          ("op", Json.String op);
                          ("value", value);
                        ])
                    conditions) );
           ])
    @ opt "format" field.format
    @ opt_num "minLength" string_of_int field.min_length
    @ opt_num "maxLength" string_of_int field.max_length
    @ opt "pattern" field.pattern
    @ opt_num "minimum" string_of_float field.minimum
    @ opt_num "maximum" string_of_float field.maximum
    @ opt_num "minItems" string_of_int field.min_items
    @ opt_num "maxItems" string_of_int field.max_items
    @ (match field.options with
       | [] -> []
       | options ->
           [
             ( "options",
               Json.Array
                 (List.map
                    (fun (value, label) ->
                      Json.Object
                        [
                          ("value", Json.String value);
                          ("label", Json.String label);
                        ])
                    options) );
           ])
    @ (if field.custom then [ ("custom", Json.Bool true) ] else [])
    @ (match field.default with
       | Some default -> [ ("default", default) ]
       | None -> [])
    @ opt "url" field.url)

(* Form.ask over the deep form state: register pending, then wait
   for the TUI/server reply or cancel to settle it. *)
let form_ask_of_state state (request : Mcp.form_request) : Mcp.form_state =
  match
    Session_deep.form_create state ~id:request.id
      ~session_id:request.session_id ~title:request.title
      ~metadata:(Some request.metadata)
      ~fields:(List.map form_field_json request.fields)
  with
  | Error _ -> Mcp.Not_answered
  | Ok entry ->
      let rec poll () =
        match Session_deep.form_get state entry.form_id with
        | Some current -> (
            match Json.find "status" current.state with
            | Some (Json.String "answered") -> (
                match Json.find "answer" current.state with
                | Some (Json.Object answer) -> Mcp.Answered answer
                | _ -> Mcp.Answered [])
            | Some (Json.String "cancelled") -> Mcp.Not_answered
            | _ ->
                Thread.delay 0.05;
                poll ())
        | None -> Mcp.Not_answered
      in
      poll ()

(* Pool maintenance (prune expired saved listings) runs once per
   database, like the pool's cached maintenance effect. *)
let maintenance_done : (string, unit) Hashtbl.t = Hashtbl.create 4
let maintenance_mutex = Mutex.create ()

let run_maintenance (db : Sqlite_store.t) =
  let path = db.Sqlite_store.path in
  Mutex.lock maintenance_mutex;
  let first = not (Hashtbl.mem maintenance_done path) in
  if first then Hashtbl.replace maintenance_done path ();
  Mutex.unlock maintenance_mutex;
  if first then Mcp_resilience.prune db

(* Assigned once connect exists (below): the credential watcher
   entry point the subscription in create forks into. *)
let credential_switched_hook : (t -> string -> unit) ref =
  ref (fun _ _ -> ())

let create ~directory ?(version = "unknown") ~credentials
    ?(refresh_send = fun _ -> Error "no refresh transport")
    ?elicitation_ask ?elicitation_reply ?form_state ?kv_db ?workspace_id
    ?identity_service ?(identities = []) ?(apps = true)
    (config : Mcp.config) =
  Option.iter run_maintenance kv_db;
  let registry =
    {
      directory;
      version;
      global_timeout = config.timeout;
      credentials;
      refresh_send;
      elicitation_ask;
      elicitation_reply;
      form_state;
      kv_db;
      workspace_id;
      form_counter = 0;
      url_elicitations = Hashtbl.create 8;
      changed_events = [];
      identity_service;
      identities;
      apps;
      started = false;
      servers =
        List.map
          (fun (name, server) ->
            {
              name;
              config = server;
              integration_id = server_integration_id ~identities name server;
              status =
                (if Mcp.server_disabled server then Mcp.Disabled
                 else Mcp.Pending);
              title = None;
              tools = [];
              prompts = [];
              prompts_stale = false;
              connection = None;
              credential_id = None;
              shared = false;
              pool_key = None;
              instructions = None;
              skills = [];
              retained = None;
              retry = None;
              ever_connected = false;
              lock = Mutex.create ();
            })
          config.servers;
    }
  in
  (* Credential watcher (index.ts): a switched account brings its
     servers back online without a restart. Forked, since the
     switch may be published from inside a connect/auth flow. *)
  Credential.subscribe_switched credentials
    (fun ~integration_id _credential_id ->
      if registry.started then
        ignore
          (Thread.create
             (fun () -> !credential_switched_hook registry integration_id)
             ()));
  registry

let of_config ~directory ?version ~credentials ?refresh_send ?elicitation_ask
    ?elicitation_reply ?form_state ?kv_db ?workspace_id ?identity_service
    ?identities ?apps ?(managed = []) config =
  (* config/plugin/policy.ts: mcp.use deny removes the server. *)
  let decoded = Mcp.of_config config in
  let decoded =
    {
      decoded with
      Mcp.servers =
        List.filter
          (fun (name, _) -> not (Managed_policy.denied managed "mcp.use" name))
          decoded.Mcp.servers;
    }
  in
  create ~directory ?version ~credentials ?refresh_send ?elicitation_ask
    ?elicitation_reply ?form_state ?kv_db ?workspace_id ?identity_service
    ?identities ?apps decoded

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

(* Server instructions from the handshake, per connected server. *)
let instructions registry =
  List.filter_map
    (fun server ->
      Option.map (fun text -> (server.name, text)) server.instructions)
    registry.servers

(* mcp/instructions.ts load, as far as this registry can see it:
   instructions are useful only when the session can reach at least
   one of the server's tools, so a server with no listed tool, or
   whose tools the policy all denies, is left out. A server whose
   tools are direct (codemode off in config) gets no execute line. *)
let guidance_summaries ?policy registry =
  List.filter_map
    (fun server ->
      match server.instructions with
      | None -> None
      | Some text ->
          let reachable =
            List.exists
              (fun (tool : Mcp.tool) ->
                match policy with
                | None -> true
                | Some policy ->
                    (Permission.evaluate policy
                       (Mcp.tool_name server.name tool.name)
                       "*")
                      .Permission.effect
                    <> Permission.Deny)
              server.tools
          in
          if not reachable then None
          else
            Some
              {
                Instructions.mcp_server = server.name;
                mcp_instructions = text;
                mcp_codemode =
                  (if Mcp.server_codemode server.config then None
                   else Some false);
              })
    registry.servers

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
let with_server_lock server f =
  Mutex.lock server.lock;
  let result = try Ok (f ()) with exn -> Error exn in
  Mutex.unlock server.lock;
  match result with Ok value -> value | Error exn -> raise exn

let record_changed registry kind server =
  registry.changed_events <- registry.changed_events @ [ (kind, server) ]

let apply_retained server =
  match server.retained with
  | Some (retained : Mcp_resilience.retained) ->
      server.tools <-
        List.map (fun (tool : Mcp.tool) -> { tool with Mcp.server = server.name })
          retained.tools;
      server.instructions <- retained.instructions;
      server.skills <- retained.skills
  | None ->
      server.tools <- [];
      server.instructions <- None;
      server.skills <- []

(* Saved listing keys for a server (index.ts savedKeys): local
   servers save under both the resolved cwd and no cwd. *)
let saved_keys registry server credential_id =
  let key cwd =
    Mcp_resilience.saved_key ?workspace_id:registry.workspace_id
      ?credential:credential_id ?cwd server.config
  in
  match server.config with
  | Mcp.Remote _ -> [ key None ]
  | Mcp.Local local ->
      [ key (Some (Mcp.resolve_cwd registry.directory local.cwd)); key None ]

let server_identity server =
  match server.config with
  | Mcp.Remote { identity = Some identity; _ } -> Some identity
  | _ -> None

(* A server that uses an identity keeps no listing across restarts:
   another account (or none) could load it. *)
let read_saved registry server =
  match registry.kv_db with
  | None -> None
  | Some db ->
      if Mcp.server_disabled server.config || server_identity server <> None
      then None
      else
        let credential_id =
          match credentials_integration server with
          | Some integration_id ->
              Option.map
                (fun entry -> entry.Credential.id)
                (latest_credential registry integration_id)
          | None -> None
        in
        List.find_map
          (fun key ->
            Mcp_resilience.decode_saved ~server:server.name (Kv.get db key))
          (saved_keys registry server credential_id)

let save_listing registry server =
  match (registry.kv_db, server.retained) with
  | Some db, Some retained when server_identity server = None ->
      let value =
        Mcp_resilience.encode_saved
          ~updated:(Int64.to_int (Sqlite_store.now_ms ()))
          retained
      in
      List.iter
        (fun key -> Kv.set db key value)
        (saved_keys registry server server.credential_id)
  | _ -> ()

let remove_saved registry server =
  match registry.kv_db with
  | Some db ->
      List.iter (Kv.remove db)
        (saved_keys registry server server.credential_id)
  | None -> ()

(* Capture the live listing as retained and persist it. *)
let capture_listing registry server =
  if server.connection <> None then begin
    server.retry <- None;
    server.ever_connected <- true
  end;
  if server.tools <> [] || server.connection <> None then begin
    server.retained <-
      Some
        {
          Mcp_resilience.tools = server.tools;
          instructions = server.instructions;
          skills = server.skills;
        };
    save_listing registry server
  end


(* index.ts events.failed: schedule the reconnect backoff a later
   request revives on. A gone server (missing refusal, never
   connected remotely) loses its saved listing and is not retried;
   a server holding retained tools retries on the short backoff; a
   cold start that may come back retries on the long one; needs_auth
   and an answered remote refusal carry no retry. *)
let note_connect_failure registry server ~refusal =
  let remote =
    match server.config with Mcp.Remote _ -> true | Mcp.Local _ -> false
  in
  let gone =
    refusal = Some Mcp.Refusal_missing && not (server.ever_connected && remote)
  in
  if gone then begin
    remove_saved registry server;
    server.retained <- None;
    apply_retained server;
    server.retry <- None
  end
  else
    let now = Int64.to_int (Sqlite_store.now_ms ()) in
    server.retry <-
      (match server.status with
       | Mcp.Needs_auth _ -> None
       | Mcp.Failed _ ->
           if server.retained <> None then
             Some (Mcp_resilience.next_retry server.retry now)
           else if refusal = Some Mcp.Refusal_answered && remote then None
           else Mcp_resilience.next_cold_start_retry server.retry now
       | _ -> None)

(* The ask a registry elicits through: the injected seam, else the
   Form service state (forms.ask), else none and elicitation is not
   advertised. *)
let elicitation_ask_of registry =
  match registry.elicitation_ask with
  | Some ask -> Some ask
  | None -> Option.map form_ask_of_state registry.form_state

let elicitation_reply_of registry form_id =
  match registry.elicitation_reply with
  | Some reply -> reply form_id
  | None ->
      Option.iter
        (fun state ->
          ignore
            (Session_deep.form_reply state ~id:form_id
               ~answer:[ (Mcp.url_elicitation_field_key, Json.Bool true) ]))
        registry.form_state

(* Interrupt a pending elicitation form (pool race losers). *)
let elicitation_cancel registry form_id =
  Option.iter
    (fun state ->
      ignore (Session_deep.form_cancel state ~id:form_id ~message:None))
    registry.form_state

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
            | Some form_id -> elicitation_reply_of registry form_id
            | None -> ());
        new_form_id =
          (fun () ->
            registry.form_counter <- registry.form_counter + 1;
            "frm_mcp" ^ string_of_int registry.form_counter);
      })
    (elicitation_ask_of registry)


let catalog_timeout_of registry server =
  let server_timeout =
    match server.config with
    | Mcp.Local local -> local.timeout
    | Mcp.Remote remote -> remote.timeout
  in
  Option.value ~default:Mcp.default_catalog_timeout
    (Mcp.resolve_timeout registry.global_timeout server_timeout).catalog
(* ---------- pool (pool.ts) ---------- *)

(* Canonical JSON: object keys sorted recursively. *)
let rec canonical_json = function
  | Json.Array items ->
      "[" ^ String.concat "," (List.map canonical_json items) ^ "]"
  | Json.Object fields ->
      let fields =
        List.sort (fun (a, _) (b, _) -> String.compare a b) fields
      in
      "{"
      ^ String.concat ","
          (List.map
             (fun (key, value) ->
               Json.to_string (Json.String key) ^ ":" ^ canonical_json value)
             fields)
      ^ "}"
  | value -> Json.to_string value

let fingerprint = function
  | None -> Json.Null
  | Some [] -> Json.Null
  | Some pairs ->
      Json.String
        (Shared_cache.fingerprint
           (canonical_json
              (Json.Object
                 (List.map (fun (k, v) -> (k, Json.String v)) pairs))))

let fingerprint_string = function
  | None -> Json.Null
  | Some secret -> Json.String (Shared_cache.fingerprint secret)

let opt_string = function Some text -> Json.String text | None -> Json.Null
let opt_int = function
  | Some value -> Json.Number (string_of_int value)
  | None -> Json.Null

(* Everything that could make two connections behave differently,
   so only identical ones are shared (pool.ts key). The server's
   name is left out; secrets appear only as fingerprints;
   disabled and pool decide whether a connection opens, not how
   it behaves. *)
let pool_key_of ~version ?credential_id ?cwd (config : Mcp.server_config) =
  let timeout_json (timeout : Mcp.timeout option) =
    let field get =
      match timeout with Some timeout -> opt_int (get timeout) | None -> Json.Null
    in
    Json.Object
      [
        ("startup", field (fun t -> t.Mcp.startup));
        ("catalog", field (fun t -> t.Mcp.catalog));
        ("execution", field (fun t -> t.Mcp.execution));
      ]
  in
  let spec =
    [
      ( "clientInfo",
        Json.Object
          [
            ("name", Json.String "opencode");
            ("version", Json.String version);
          ] );
      ("skills", Json.Bool false);
      ("apps", Json.Bool false);
    ]
  in
  let common protocol timeout =
    [
      ("timeout", timeout_json timeout);
      ( "protocol",
        Json.String
          (Mcp.protocol_to_string (Option.value ~default:Mcp.Auto protocol)) );
      ("disabled", Json.Null);
      ("pool", Json.Null);
    ]
  in
  match config with
  | Mcp.Remote remote ->
      let oauth =
        match remote.oauth with
        | Mcp.Oauth_disabled -> Json.Bool false
        | Mcp.Oauth_default ->
            Json.Object
              [
                ("client_id", Json.Null);
                ("client_secret", Json.Null);
                ("scope", Json.Null);
                ("callback_port", Json.Null);
                ("redirect_uri", Json.Null);
                ("auth_server_metadata_url", Json.Null);
              ]
        | Mcp.Oauth_config oauth ->
            Json.Object
              [
                ("client_id", opt_string oauth.client_id);
                ("client_secret", fingerprint_string oauth.client_secret);
                ("scope", opt_string oauth.scope);
                ("callback_port", opt_int oauth.callback_port);
                ("redirect_uri", opt_string oauth.redirect_uri);
                ( "auth_server_metadata_url",
                  opt_string oauth.auth_server_metadata_url );
              ]
      in
      canonical_json
        (Json.Object
           (spec
           @ [ ("type", Json.String "remote") ]
           @ common remote.protocol remote.timeout
           @ [
               ("credential", opt_string credential_id);
               ("url", Json.String remote.url);
               ("headers", fingerprint remote.headers);
               ("oauth", oauth);
               ("codemode", Json.Bool (remote.codemode <> Some false));
             ]))
  | Mcp.Local local ->
      canonical_json
        (Json.Object
           (spec
           @ [ ("type", Json.String "local") ]
           @ common local.protocol local.timeout
           @ [
               ("plane", Json.String "host");
               ( "command",
                 Json.Array (List.map (fun part -> Json.String part) local.command) );
               ("cwd", opt_string cwd);
               ("environment", fingerprint local.environment);
               ("codemode", Json.Null);
             ]))

(* Remote servers share unless they opt out; local servers only
   when they opt in. A server that uses an identity is never
   shared, and neither is a legacy-pinned one (index.ts). *)
let pooled_eligible = function
  | Mcp.Remote remote ->
      remote.identity = None && remote.protocol <> Some Mcp.Legacy
      && remote.pool <> Some false
  | Mcp.Local local ->
      local.protocol <> Some Mcp.Legacy && local.pool = Some true

type pool_slot = {
  s_key : string;
  s_connection : connection;
  mutable s_holders : (t * server_state) list;
  mutable s_tools : Mcp.tool list;
  mutable s_prompts : Mcp.prompt list;
  mutable s_prompts_stale : bool;
  mutable s_title : string option;
  mutable s_instructions : string option;
  mutable s_skills : Mcp.skill list;
}

let pool_slots : (string, pool_slot) Hashtbl.t = Hashtbl.create 16
let pool_unpoolable : (string, [ `Refused | `Legacy ]) Hashtbl.t =
  Hashtbl.create 16

let pool_unfixed : (string, unit) Hashtbl.t = Hashtbl.create 16
let pool_mutex = Mutex.create ()

let with_pool_lock f =
  Mutex.lock pool_mutex;
  let result = try Ok (f ()) with exn -> Error exn in
  Mutex.unlock pool_mutex;
  match result with Ok value -> value | Error exn -> raise exn

(* A pooled open in flight (pool.ts slot outcome): concurrent
   joiners wait for the outcome instead of opening a second shared
   connection for the same key. *)
type pool_outcome =
  | Pool_connected
  | Pool_private
  | Pool_failed of string * Mcp.connect_refusal option

type pool_opening = {
  mutable outcome : pool_outcome option;
  (* pool.ts outcome carries the refusal so waiting holders fail
     the same way the opener did. *)
  mutable failure_refusal : Mcp.connect_refusal option;
  mutable holders : (t * server_state) list;
  condition : Condition.t;
}

let pool_openings : (string, pool_opening) Hashtbl.t = Hashtbl.create 16

(* endpointLoads (pool.ts/connection.ts): unshared remote endpoint
   handshakes take turns per URL across registries, so the endpoint
   does not receive a startup burst. Shared connections skip it. *)
let endpoint_loads : (string, Mutex.t) Hashtbl.t = Hashtbl.create 16
let endpoint_loads_mutex = Mutex.create ()

let with_endpoint_load url f =
  let lock =
    Mutex.lock endpoint_loads_mutex;
    let lock =
      match Hashtbl.find_opt endpoint_loads url with
      | Some lock -> lock
      | None ->
          let lock = Mutex.create () in
          Hashtbl.replace endpoint_loads url lock;
          lock
    in
    Mutex.unlock endpoint_loads_mutex;
    lock
  in
  Mutex.lock lock;
  let result = try Ok (f ()) with exn -> Error exn in
  Mutex.unlock lock;
  match result with Ok value -> value | Error exn -> raise exn

(* Catalog entries carry the opener's server name on a shared
   connection; each holder sees its own. *)
let rename_tool name (tool : Mcp.tool) = { tool with Mcp.server = name }
let rename_prompt name (prompt : Mcp.prompt) = { prompt with Mcp.server = name }


let disconnect server =
  (match (server.shared, server.pool_key) with
   | true, Some key ->
       with_pool_lock (fun () ->
           match Hashtbl.find_opt pool_slots key with
           | Some slot ->
               slot.s_holders <-
                 List.filter (fun (_, holder) -> holder != server) slot.s_holders;
               if slot.s_holders = [] then begin
                 Hashtbl.remove pool_slots key;
                 close_connection slot.s_connection
               end
           | None -> ())
   | _ -> (
       match server.connection with
       | Some connection -> close_connection connection
       | None -> ()));
  server.connection <- None;
  server.shared <- false;
  server.pool_key <- None;
  (* The retained listing survives a drop (resilience.ts). *)
  apply_retained server;
  server.prompts <- [];
  server.prompts_stale <- false;
  if server.status = Mcp.Connected then server.status <- Mcp.Pending

let close_all registry = List.iter disconnect registry.servers

(* Relist tools after a list-changed notification and announce;
   a failed relist keeps the last list (connection.ts). *)
let refresh_tools registry (server : server_state) =
  match server.connection with
  | None -> ()
  | Some connection ->
      let timeout = catalog_timeout_of registry server in
      let codemode = Mcp.server_codemode server.config in
      let result =
        match connection with
        | Local_client client ->
            Mcp.tools_list ~codemode ~timeout_ms:timeout client
        | Remote_client client ->
            Result.map_error Mcp_remote.error_to_string
              (Mcp_remote.tools_list ~codemode ~timeout_ms:timeout client)
      in
      (match result with
       | Ok tools ->
           server.tools <- List.map (rename_tool server.name) tools;
           capture_listing registry server;
           (match (server.shared, server.pool_key) with
            | true, Some key ->
                with_pool_lock (fun () ->
                    match Hashtbl.find_opt pool_slots key with
                    | Some slot ->
                        slot.s_tools <- tools;
                        List.iter
                          (fun (_, holder) ->
                            if holder != server then
                              holder.tools <-
                                List.map (rename_tool holder.name) tools)
                          slot.s_holders
                    | None -> ())
            | _ -> ())
       | Error _ -> ());
      record_changed registry "mcp.tools.changed" server.name

(* One server: disabled stays disabled; a pooled server joins
   the shared connection for its key or opens it (roots
   undeclared, elicitations bound per request); a server that
   negotiates legacy or refuses the pooled handshake is never
   shared and connects on its own. Tools/list is part of
   becoming connected; its failure fails the server. *)
let rec connect_locked registry server =
  disconnect server;
  (* Seed the retained listing from the saved one (index.ts load). *)
  if server.retained = None then begin
    server.retained <- read_saved registry server;
    apply_retained server
  end;
  if Mcp.server_disabled server.config then begin
    server.status <- Mcp.Disabled;
    Ok ()
  end
  else
    let key =
      if pooled_eligible server.config then
        let credential_id =
          match server.config with
          | Mcp.Remote _ -> (
              match credentials_integration server with
              | Some integration_id ->
                  Option.map
                    (fun entry -> entry.Credential.id)
                    (latest_credential registry integration_id)
              | None -> None)
          | Mcp.Local _ -> None
        in
        let cwd =
          match server.config with
          | Mcp.Local local ->
              if local.cwd = None then
                Hashtbl.replace pool_unfixed server.name ();
              Some (Mcp.resolve_cwd registry.directory local.cwd)
          | Mcp.Remote _ -> None
        in
        Some
          (pool_key_of ~version:registry.version ?credential_id ?cwd
             server.config)
      else None
    in
    match key with
    | Some key when not (Hashtbl.mem pool_unpoolable key) ->
        connect_pooled registry server key
    | Some key -> (
        (* Remembered unpoolable: legacy ones skip the probe. *)
        match Hashtbl.find_opt pool_unpoolable key with
        | Some `Legacy ->
            connect_private registry server ~force_protocol:Mcp.Legacy ()
        | _ -> connect_private registry server ())
    | None -> connect_private registry server ()

and connect_pooled registry server key =
  (* Join an open slot, wait out an open in flight, or claim the
     open (pool.ts acquire: one slot, one outcome). *)
  let claim =
    with_pool_lock (fun () ->
        match Hashtbl.find_opt pool_slots key with
        | Some slot ->
            if not (List.exists (fun (_, h) -> h == server) slot.s_holders)
            then slot.s_holders <- slot.s_holders @ [ (registry, server) ];
            `Joined slot
        | None -> (
            match Hashtbl.find_opt pool_openings key with
            | Some opening ->
                opening.holders <- opening.holders @ [ (registry, server) ];
                `Waiting opening
            | None ->
                let opening =
                  {
                    outcome = None;
                    failure_refusal = None;
                    holders = [ (registry, server) ];
                    condition = Condition.create ();
                  }
                in
                Hashtbl.replace pool_openings key opening;
                `Opening opening))
  in
  match claim with
  | `Waiting opening ->
      Mutex.lock pool_mutex;
      while opening.outcome = None do
        Condition.wait opening.condition pool_mutex
      done;
      let outcome = opening.outcome in
      Mutex.unlock pool_mutex;
      (match outcome with
       | Some Pool_connected -> connect_pooled registry server key
       | Some Pool_private -> (
           match Hashtbl.find_opt pool_unpoolable key with
           | Some `Legacy ->
               connect_private registry server ~force_protocol:Mcp.Legacy ()
           | _ -> connect_private registry server ())
       | Some (Pool_failed (message, refusal)) ->
           server.status <- Mcp.Failed message;
           note_connect_failure registry server ~refusal;
           Error message
       | None -> connect_private registry server ())
  | `Opening opening ->
      let result = connect_pooled_open registry server key opening in
      let outcome =
        if Hashtbl.mem pool_slots key then Pool_connected
        else if Hashtbl.mem pool_unpoolable key then Pool_private
        else
          match result with
          | Error message -> Pool_failed (message, opening.failure_refusal)
          | Ok () -> Pool_private
      in
      Mutex.lock pool_mutex;
      opening.outcome <- Some outcome;
      Hashtbl.remove pool_openings key;
      Condition.broadcast opening.condition;
      Mutex.unlock pool_mutex;
      result
  | `Joined slot -> (
      match Some slot with
  | Some slot ->
      server.connection <- Some slot.s_connection;
      server.shared <- true;
      server.pool_key <- Some key;
      server.title <- slot.s_title;
      server.instructions <- slot.s_instructions;
      server.tools <- List.map (rename_tool server.name) slot.s_tools;
      server.prompts <- List.map (rename_prompt server.name) slot.s_prompts;
      server.prompts_stale <- slot.s_prompts_stale;
      server.skills <- slot.s_skills;
      server.status <- Mcp.Connected;
      capture_listing registry server;
      List.iter
        (fun kind -> record_changed registry kind server.name)
        [
          "mcp.tools.changed";
          "mcp.resources.changed";
          "mcp.prompts.changed";
          "mcp.skills.changed";
        ];
      Ok ()
  | None -> Ok ())

and connect_pooled_open registry server key opening =
      (* Open the shared connection: no roots, an elicitation the
         server cannot tie to a request races every holder and the
         first answer wins, the others' forms cancelled (pool.ts
         raceAll; per-request binding reaches the calling holder),
         changes broadcast to every holder. *)
      let holders () =
        with_pool_lock (fun () ->
            match Hashtbl.find_opt pool_slots key with
            | Some slot -> slot.s_holders
            | None -> opening.holders)
      in
      let shared_elicitation =
        if
          List.exists
            (fun (holder_registry, _) ->
              elicitation_ask_of holder_registry <> None)
            (holders ())
        then
          Some
            {
              Mcp.ask =
                (fun request ->
                  let racers =
                    List.filter_map
                      (fun (holder_registry, holder) ->
                        Option.map
                          (fun handler -> (holder_registry, holder, handler))
                          (elicitation_handler holder_registry))
                      (holders ())
                  in
                  match racers with
                  | [] -> Mcp.Not_answered
                  | [ (_, _, handler) ] -> handler.Mcp.ask request
                  | _ ->
                      registry.form_counter <- registry.form_counter + 1;
                      let race_id = registry.form_counter in
                      let mutex = Mutex.create () in
                      let condition = Condition.create () in
                      let winner = ref None in
                      List.iteri
                        (fun index (holder_registry, holder, handler) ->
                          (* Each racer's form gets its own id so the
                             losers can be cancelled; the title shows
                             this holder's server name. *)
                          let form_id =
                            Printf.sprintf "frm_mcp_race_%d_%d" race_id
                              index
                          in
                          let request =
                            {
                              request with
                              Mcp.id =
                                (match request.Mcp.id with
                                 | Some _ -> Some form_id
                                 | None -> Some form_id);
                              title =
                                holder.name ^ " is requesting input";
                            }
                          in
                          ignore
                            (Thread.create
                               (fun () ->
                                 let state =
                                   try handler.Mcp.ask request
                                   with _ -> Mcp.Not_answered
                                 in
                                 Mutex.lock mutex;
                                 (match !winner with
                                  | None -> winner := Some (index, state)
                                  | Some _ -> ());
                                 Condition.broadcast condition;
                                 Mutex.unlock mutex;
                                 ignore holder_registry)
                               ()))
                        racers;
                      Mutex.lock mutex;
                      while !winner = None do
                        Condition.wait condition mutex
                      done;
                      let winner_index, state =
                        Option.get !winner
                      in
                      Mutex.unlock mutex;
                      List.iteri
                        (fun index (holder_registry, _, _) ->
                          if index <> winner_index then
                            elicitation_cancel holder_registry
                              (Printf.sprintf "frm_mcp_race_%d_%d" race_id
                                 index))
                        racers;
                      state);
              complete = (fun ~server:_ ~elicitation_id:_ -> ());
              new_form_id =
                (fun () ->
                  registry.form_counter <- registry.form_counter + 1;
                  "frm_mcp" ^ string_of_int registry.form_counter);
            }
        else None
      in
      let broadcast kind =
        List.iter
          (fun (holder_registry, holder) ->
            if kind = "tools" then refresh_tools holder_registry holder
            else begin
              if kind = "prompts" then holder.prompts_stale <- true;
              record_changed holder_registry
                ("mcp." ^ kind ^ ".changed") holder.name
            end)
          (holders ())
      in
      let on_tools_changed () = broadcast "tools" in
      let on_prompts_changed () = broadcast "prompts" in
      let on_resources_changed () = broadcast "resources" in
      let codemode = Mcp.server_codemode server.config in
      let timeout = catalog_timeout_of registry server in
      let opened =
        match server.config with
        | Mcp.Local local -> (
            match
              Mcp.connect_local_ex ~version:registry.version
                ?elicitation:shared_elicitation ~on_tools_changed
                ~on_prompts_changed ~on_resources_changed ~roots:false
                ~events:true ~skills:true ~apps:registry.apps
                ~directory:registry.directory ~name:server.name
                ~global_timeout:registry.global_timeout local
            with
            | Error failure -> Error (`Failed failure)
            | Ok client ->
                if not client.modern then begin
                  Mcp.close client;
                  Error `Legacy
                end
                else
                  Ok
                    ( Local_client client,
                      Mcp.server_title client,
                      Mcp.instructions client,
                      Mcp.tools_list ~codemode ~timeout_ms:timeout client ))
        | Mcp.Remote remote -> (
            server.credential_id <-
              (match credentials_integration server with
               | Some integration_id ->
                   Option.map
                     (fun entry -> entry.Credential.id)
                     (latest_credential registry integration_id)
               | None -> None);
            match
              Mcp_remote.connect_remote_ex ~version:registry.version
                ~provider:(auth_provider registry server)
                ?elicitation:shared_elicitation ~on_tools_changed
                ~on_prompts_changed ~on_resources_changed ~roots:false
                ~events:true ~skills:true ~apps:registry.apps
                ~directory:registry.directory ~name:server.name
                ~global_timeout:registry.global_timeout remote
            with
            | Error failure -> Error (`Remote_failed failure)
            | Ok client ->
                if not client.modern then begin
                  Mcp_remote.close client;
                  Error `Legacy
                end
                else
                  Ok
                    ( Remote_client client,
                      Mcp_remote.server_title client,
                      Mcp_remote.instructions client,
                      Result.map_error Mcp_remote.error_to_string
                        (Mcp_remote.tools_list ~codemode ~timeout_ms:timeout
                           client) ))
      in
      match opened with
      | Error `Legacy ->
          Hashtbl.replace pool_unpoolable key `Legacy;
          connect_private registry server ~force_protocol:Mcp.Legacy ()
      | Error (`Failed failure) ->
          if failure.Mcp.refusal = Some Mcp.Refusal_answered then begin
            Hashtbl.replace pool_unpoolable key `Refused;
            connect_private registry server ()
          end
          else begin
            opening.failure_refusal <- failure.Mcp.refusal;
            server.status <- Mcp.Failed failure.Mcp.message;
            note_connect_failure registry server ~refusal:failure.Mcp.refusal;
            Error failure.Mcp.message
          end
      | Error (`Remote_failed failure) ->
          if failure.Mcp_remote.refusal = Some Mcp.Refusal_answered then begin
            Hashtbl.replace pool_unpoolable key `Refused;
            connect_private registry server ()
          end
          else begin
            opening.failure_refusal <- failure.Mcp_remote.refusal;
            server.status <- Mcp_remote.status_of_error failure.Mcp_remote.error;
            note_connect_failure registry server
              ~refusal:failure.Mcp_remote.refusal;
            Error (Mcp_remote.error_to_string failure.Mcp_remote.error)
          end
      | Ok (connection, title, instructions, tools_result) -> (
          match tools_result with
          | Error message ->
              close_connection connection;
              server.status <- Mcp.Failed message;
              note_connect_failure registry server ~refusal:None;
              Error message
          | Ok tools ->
              let slot =
                {
                  s_key = key;
                  s_connection = connection;
                  s_holders = opening.holders;
                  s_tools = tools;
                  s_prompts = [];
                  s_prompts_stale = false;
                  s_title = title;
                  s_instructions = instructions;
                  s_skills = [];
                }
              in
              with_pool_lock (fun () -> Hashtbl.replace pool_slots key slot);
              server.connection <- Some connection;
              server.shared <- true;
              server.pool_key <- Some key;
              server.title <- title;
              server.instructions <- instructions;
              server.tools <- List.map (rename_tool server.name) tools;
              server.status <- Mcp.Connected;
              load_prompts registry server connection;
              slot.s_prompts <- server.prompts;
              slot.s_prompts_stale <- server.prompts_stale;
              load_skills registry server connection;
              slot.s_skills <- server.skills;
              capture_listing registry server;
              Ok ())

and load_prompts registry server connection =
  let timeout = catalog_timeout_of registry server in
  let result =
    match connection with
    | Local_client client -> Mcp.prompts_list ~timeout_ms:timeout client
    | Remote_client client ->
        Result.map_error Mcp_remote.error_to_string
          (Mcp_remote.prompts_list ~timeout_ms:timeout client)
  in
  server.prompts <-
    List.map (rename_prompt server.name) (Result.value ~default:[] result);
  server.prompts_stale <- false;
  record_changed registry "mcp.prompts.changed" server.name

and load_skills registry server connection =
  let timeout = catalog_timeout_of registry server in
  let result =
    match connection with
    | Local_client client -> Mcp.skills_list ~timeout_ms:timeout client
    | Remote_client client ->
        Result.map_error Mcp_remote.error_to_string
          (Mcp_remote.skills_list ~timeout_ms:timeout client)
  in
  server.skills <- Result.value ~default:[] result;
  record_changed registry "mcp.skills.changed" server.name

and connect_private registry server ?force_protocol () =
  let codemode = Mcp.server_codemode server.config in
  let on_tools_changed () = refresh_tools registry server in
  let on_prompts_changed () =
    server.prompts_stale <- true;
    record_changed registry "mcp.prompts.changed" server.name
  in
  let on_resources_changed () =
    record_changed registry "mcp.resources.changed" server.name;
    (match server.connection with
     | Some connection -> load_skills registry server connection
     | None -> ())
  in
  let elicitation = elicitation_handler registry in
  let finish connection title instructions tools_result =
    match tools_result with
    | Ok tools ->
        server.connection <- Some connection;
        server.title <- title;
        server.instructions <- instructions;
        server.tools <- tools;
        server.status <- Mcp.Connected;
        load_prompts registry server connection;
        load_skills registry server connection;
        capture_listing registry server;
        Ok ()
    | Error message ->
        close_connection connection;
        server.status <- Mcp.Failed message;
        note_connect_failure registry server ~refusal:None;
        Error message
  in
  match server.config with
  | Mcp.Local local -> (
      let local =
        match force_protocol with
        | Some protocol -> { local with Mcp.protocol = Some protocol }
        | None -> local
      in
      match
        Mcp.connect_local_ex ~version:registry.version ?elicitation
          ~on_tools_changed ~on_prompts_changed ~on_resources_changed
          ~events:true ~skills:true ~apps:registry.apps
          ~directory:registry.directory ~name:server.name
          ~global_timeout:registry.global_timeout local
      with
      | Error failure ->
          server.status <- Mcp.Failed failure.Mcp.message;
          note_connect_failure registry server ~refusal:failure.Mcp.refusal;
          Error failure.Mcp.message
      | Ok client ->
          finish (Local_client client) (Mcp.server_title client)
            (Mcp.instructions client)
            (Mcp.tools_list ~codemode
               ~timeout_ms:(catalog_timeout_of registry server) client))
  | Mcp.Remote remote -> (
      let remote =
        match force_protocol with
        | Some protocol -> { remote with Mcp.protocol = Some protocol }
        | None -> remote
      in
      server.credential_id <-
        (match credentials_integration server with
         | Some integration_id ->
             Option.map
               (fun entry -> entry.Credential.id)
               (latest_credential registry integration_id)
         | None -> None);
      (* Unshared remote handshakes take turns per endpoint
         (connection.ts endpointLoads). *)
      with_endpoint_load remote.url (fun () ->
      match
        Mcp_remote.connect_remote_ex ~version:registry.version
          ~provider:(auth_provider registry server) ?elicitation
          ~on_tools_changed ~on_prompts_changed ~on_resources_changed
          ~events:true ~skills:true ~apps:registry.apps
          ~directory:registry.directory ~name:server.name
          ~global_timeout:registry.global_timeout remote
      with
      | Error failure ->
          server.status <- Mcp_remote.status_of_error failure.Mcp_remote.error;
          note_connect_failure registry server
            ~refusal:failure.Mcp_remote.refusal;
          Error (Mcp_remote.error_to_string failure.Mcp_remote.error)
      | Ok client -> (
          match
            Mcp_remote.tools_list ~codemode
              ~timeout_ms:(catalog_timeout_of registry server) client
          with
          | Ok tools ->
              finish (Remote_client client) (Mcp_remote.server_title client)
                (Mcp_remote.instructions client) (Ok tools)
          | Error error ->
              finish (Remote_client client) None None
                (Error (Mcp_remote.error_to_string error))
              |> Result.map_error (fun message ->
                     server.status <- Mcp_remote.status_of_error error;
                     message))))


(* Lifecycle operations serialize per server (index.ts locks). *)
let connect registry server =
  registry.started <- true;
  with_server_lock server (fun () -> connect_locked registry server)

(* Another account's tools never carry over: stop, swap directly to
   a listing saved for the new credential (or none), start again
   (index.ts switchCredential). *)
let switch_credential registry server =
  with_server_lock server (fun () ->
      disconnect server;
      server.retained <- read_saved registry server;
      apply_retained server;
      record_changed registry "mcp.tools.changed" server.name;
      ignore (connect_locked registry server))

(* Credential watcher (index.ts reconnect): every server on the
   switched integration follows its sign-in. *)
let credential_switched registry integration_id =
  List.iter
    (fun server ->
      if
        credentials_integration server = Some integration_id
        && not (Mcp.server_disabled server.config)
      then switch_credential registry server)
    registry.servers

let () = credential_switched_hook := credential_switched

(* Credential events reach only this process, so a server waiting
   for sign-in also checks for an account another process selected
   (index.ts reauthenticate). *)
let reauthenticate registry name =
  match find registry name with
  | Some server -> (
      match server.status with
      | Mcp.Needs_auth _ ->
          let current =
            match credentials_integration server with
            | Some integration_id ->
                Option.map
                  (fun entry -> entry.Credential.id)
                  (latest_credential registry integration_id)
            | None -> None
          in
          if current <> server.credential_id then
            switch_credential registry server
      | _ -> ())
  | None -> ()

(* Every configured server, in config order; one failure is a
   status, not a stop. Returns the statuses for mcp list. *)
let connect_all registry =
  List.iter (fun server -> ignore (connect registry server)) registry.servers;
  statuses registry

(* index.ts ensureReady/revive: a request reconnects a failed
   server only once its backoff has passed; a needs_auth server
   first checks for an account another process selected. *)
let ensure_ready registry server =
  if server.connection = None then
    match server.status with
    | Mcp.Needs_auth _ -> reauthenticate registry server.name
    | _ -> (
        match server.retry with
        | Some scheduled
          when Int64.to_int (Sqlite_store.now_ms ()) >= scheduled.retry_at ->
            (* Revive under the server lock, rechecking inside it:
               concurrent requests share one attempt (index.ts). *)
            registry.started <- true;
            with_server_lock server (fun () ->
                if server.connection = None then
                  match server.retry with
                  | Some scheduled
                    when Int64.to_int (Sqlite_store.now_ms ())
                         >= scheduled.retry_at ->
                      ignore (connect_locked registry server)
                  | _ -> ())
        | _ -> ())

(* index.ts awaitStartup: servers without retained tools have
   nothing a call could revive, so a due cold-start retry runs
   here (forked, like the original; it never holds a step). *)
let await_startup registry =
  let now = Int64.to_int (Sqlite_store.now_ms ()) in
  List.iter
    (fun server ->
      match server.retry with
      | Some scheduled
        when server.retained = None && server.connection = None
             && now >= scheduled.retry_at ->
          ignore
            (Thread.create (fun () -> ensure_ready registry server) ())
      | _ -> ())
    registry.servers

let connect_one registry name =
  match find registry name with
  | None -> Error (Mcp_remote.auth_not_found name)
  | Some server -> connect registry server

(* handlers/mcp.ts add: register (replacing any same-name server)
   and connect; remove drops it; disconnect keeps the row as
   disabled. *)
let add_server registry name config_json =
  match Mcp.decode_server config_json with
  | None -> ()
  | Some config ->
      (match find registry name with
       | Some old -> disconnect old
       | None -> ());
      let server =
        {
          name;
          config;
          integration_id =
            server_integration_id ~identities:registry.identities name config;
          status =
            (if Mcp.server_disabled config then Mcp.Disabled else Mcp.Pending);
          title = None;
          tools = [];
          prompts = [];
          prompts_stale = false;
          connection = None;
          credential_id = None;
          shared = false;
          pool_key = None;
          instructions = None;
          skills = [];
          retained = None;
          retry = None;
          ever_connected = false;
          lock = Mutex.create ();
        }
      in
      registry.servers <-
        List.filter (fun candidate -> candidate.name <> name) registry.servers
        @ [ server ];
      if not (Mcp.server_disabled config) then
        ignore (connect registry server)

let remove_server registry name =
  match find registry name with
  | None -> false
  | Some server ->
      disconnect server;
      registry.servers <-
        List.filter (fun candidate -> candidate.name <> name) registry.servers;
      true

let disconnect_one registry name =
  match find registry name with
  | None -> false
  | Some server ->
      disconnect server;
      server.status <- Mcp.Disabled;
      true

(* ---------- tools for the loop and the provider ---------- *)

let all_tools registry =
  (* tool/mcp.ts flush: a catalog read runs awaitStartup first. *)
  await_startup registry;
  List.concat_map (fun server -> server.tools) registry.servers

(* tool/mcp.ts: with MCP Apps enabled, app-only tools (visibility
   without "model") are hidden from the model. *)
let model_tools registry =
  if not registry.apps then all_tools registry
  else
    List.filter
      (fun tool -> List.mem "model" (Mcp.app_view tool).Mcp.visibility)
      (all_tools registry)


(* ToolDefinition.async / native declared by an MCP server in the
   tool _meta (ai schema/tools.ts); read through when present. *)
let meta_async (tool : Mcp.tool) =
  match tool.meta with
  | Some meta -> (
      match Json.find "async" meta with
      | Some (Json.Bool value) -> Some value
      | _ -> None)
  | None -> None

let meta_native (tool : Mcp.tool) =
  match tool.meta with
  | Some meta -> (
      match Json.find "native" meta with
      | Some (Json.Object _ as value) -> Some value
      | _ -> None)
  | None -> None

(* ToolDefinition.freeform declared by an MCP server in the tool
   _meta (ai schema/tools.ts); read through when present. *)
let meta_freeform (tool : Mcp.tool) =
  Option.bind tool.meta (fun meta ->
      Option.bind (Json.find "freeform" meta) Ai_freeform.format_of_json)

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
        codemode_description = None;
        permission_action = effective_name tool;
        codemode = Tool_loop.Codemode;
        namespace = None;
        leaf_name = effective_name tool;
        idempotent = false;
        pinned = false;
        async_ = meta_async tool;
        native =
          Option.map
            (fun json ->
              let rec convert : Json.t -> Message.json = function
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
                | Json.Array items -> Message.Array (List.map convert items)
                | Json.Object fields ->
                    Message.Object
                      (List.map (fun (key, value) -> (key, convert value)) fields)
              in
              convert json)
            (meta_native tool);
        freeform = meta_freeform tool;
      })
    (model_tools registry)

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
        async_ = meta_async tool;
        native = Option.map message_json_of_json (meta_native tool);
        freeform = meta_freeform tool;
      })
    (model_tools registry)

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

let error_message_of_result ?(codemode = false) (result : Mcp.call_result) =
  let text =
    result.content
    |> List.filter_map (function Mcp.Text text -> Some text | Mcp.Media _ -> None)
    |> String.concat "\n"
    |> String.trim
  in
  match result.structured with
  | Some structured when codemode || text = "" -> Json.to_string structured
  | _ -> if text = "" then "MCP tool returned an error" else text

(* Dispatch for Tool_loop.execute_call's unknown names: returns
   None when the name is not a connected MCP tool, so the caller
   falls through to its own unknown-tool settlement. Permission
   goes through Tool_loop.authorize, so deny/ask/decline settle
   exactly like the built-in tools. *)
let execute registry context (call : Tool_loop.call) =
  match find_tool registry call.name with
  | Some tool
    when registry.apps
         && not (List.mem "model" (Mcp.app_view tool).Mcp.visibility) ->
      None
  | None -> None
  | Some tool -> (
      (match find registry tool.server with
       | Some server -> ensure_ready registry server
       | None -> ());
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
                let elicitation = elicitation_handler registry in
                let call_once connection =
                  match connection with
                  | Local_client client ->
                      Result.map_error
                        (fun message -> (message, false))
                        (Mcp.tools_call ?elicitation
                           ~session_id:context.session_id ~timeout_ms:timeout
                           client ~name:tool.name ~arguments)
                  | Remote_client client -> (
                      match
                        Mcp_remote.tools_call ?elicitation
                          ~session_id:context.session_id ~timeout_ms:timeout
                          client ~name:tool.name ~arguments
                      with
                      | Ok result -> Ok result
                      | Error error ->
                          (match error with
                           | Mcp_remote.Needs_auth _ ->
                               server.status <-
                                 Mcp_remote.status_of_error error
                           | _ -> ());
                          Error
                            ( Mcp_remote.error_to_string error,
                              match error with
                              | Mcp_remote.Session_expired _
                              | Mcp_remote.Request_interrupted _ -> true
                              | _ -> false ))
                in
                (* connection.ts recovering(): a session-expired or
                   interrupted call reconnects once and retries on
                   the replacement connection. *)
                let result =
                  match call_once connection with
                  | Error (_, true) -> (
                      match connect registry server with
                      | Ok () -> (
                          match server.connection with
                          | Some replacement ->
                              Result.map_error fst (call_once replacement)
                          | None ->
                              Error
                                "MCP request was interrupted when the connection was replaced")
                      | Error message -> Error message)
                  | Error (message, false) -> Error message
                  | Ok result -> Ok result
                in
                match result with
                | Error message -> Tool_loop.failed call "tool.execution" message
                | Ok result ->
                    if result.is_error then
                      Tool_loop.failed call "tool.execution"
                        (error_message_of_result ~codemode:context.codemode result)
                    else
                      Tool_loop.settle call
                        (Tool_loop.Completed
                           {
                             content = content_of_result result;
                             metadata =
                               (let base =
                                  match result.meta with
                                  | Some meta -> (
                                      match message_json_of_json meta with
                                      | Message.Object fields -> fields
                                      | _ -> [])
                                  | None -> []
                                in
                                let view = Mcp.app_view tool in
                                match
                                  if registry.apps then view.Mcp.resource_uri
                                  else None
                                with
                                | Some resource_uri ->
                                    Some
                                      (base
                                      @ [
                                          ( "mcpApp",
                                            message_json_of_json
                                              (Json.Object
                                                 ([
                                                    ( "server",
                                                      Json.String tool.server );
                                                    ( "resourceUri",
                                                      Json.String resource_uri );
                                                    ( "content",
                                                      Json.Array
                                                        (List.filter
                                                           (fun block ->
                                                             match block with
                                                             | Json.Object fields -> (
                                                                 match
                                                                   Mcp.string_field
                                                                     fields "type"
                                                                 with
                                                                 | Some
                                                                     ( "text"
                                                                     | "resource_link"
                                                                     | "resource" ) ->
                                                                     true
                                                                 | _ -> false)
                                                             | _ -> false)
                                                           result.blocks) );
                                                  ]
                                                 @ (match result.structured with
                                                    | Some structured ->
                                                        [ ( "structuredContent",
                                                            structured ) ]
                                                    | None -> [])
                                                 @
                                                 match result.meta with
                                                 | Some meta ->
                                                     [ ("meta", meta) ]
                                                 | None -> [])) );
                                        ])
                                | None ->
                                    if base = [] then None else Some base);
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
            | Unix.Unix_error (err, _, _) ->
                Tool_loop.failed call "unknown" (Unix.error_message err)
            | Sys_error message -> Tool_loop.failed call "unknown" message
            | exn -> Tool_loop.failed call "tool.execution" (Printexc.to_string exn)
          in
          Some settled
      | Some _server ->
          (* tool/mcp.ts: catalog snapshot keeps the tool; permission
             first, then not-available failure. *)
          Some
            (try
               ignore
                 (Tool_loop.authorize context call
                    ~action:(effective_name tool) ~resources:[ "*" ]
                    ~save:(Some [ "*" ]));
               Tool_loop.failed call "tool.execution"
                 (Printf.sprintf "MCP server \"%s\" is not available"
                    tool.server)
             with
             | Tool_loop.Blocked_call blocked ->
                 Tool_loop.failed call "permission.rejected"
                   (Permission.blocked_message blocked)
             | Tool_loop.Corrected_call feedback ->
                 Tool_loop.failed call "permission.rejected" feedback
             | Tool_loop.Declined_call ->
                 Tool_loop.settle call Tool_loop.Declined)
      | None -> None)

(* execute_calls with MCP dispatch ahead of the built-ins, sharing
   Tool_loop's concurrent execution and decline settlement. *)
let execute_calls registry context calls =
  Tool_loop.reset_declined context;
  Tool_loop.execute_calls_with
    (fun call ->
      match execute registry context call with
      | Some settled -> settled
      | None -> Tool_loop.execute_call context call)
    calls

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

let refresh_prompts registry (server : server_state) =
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
       | Ok prompts ->
           server.prompts <-
             List.map (rename_prompt server.name) prompts;
           (match (server.shared, server.pool_key) with
            | true, Some key ->
                with_pool_lock (fun () ->
                    match Hashtbl.find_opt pool_slots key with
                    | Some slot ->
                        slot.s_prompts <- prompts;
                        slot.s_prompts_stale <- false;
                        List.iter
                          (fun (_, holder) ->
                            if holder != server then begin
                              holder.prompts <-
                                List.map (rename_prompt holder.name) prompts;
                              holder.prompts_stale <- false
                            end)
                          slot.s_holders
                    | None -> ())
            | _ -> ())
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
      ensure_ready registry entry;
      match entry.connection with
      | None -> Ok None
      | Some connection ->
          let timeout = execution_timeout registry entry in
          let elicitation = elicitation_handler registry in
          let result =
            match connection with
            | Local_client client ->
                Mcp.prompt_get ?elicitation ~timeout_ms:timeout client ~name
                  ~args
            | Remote_client client ->
                Result.map_error Mcp_remote.error_to_string
                  (Mcp_remote.prompt_get ?elicitation ~timeout_ms:timeout
                     client ~name ~args)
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
  Result.map
    (fun resources ->
      sort_catalog
        {
          resources =
            List.map
              (fun (resource : Mcp.resource) ->
                { resource with Mcp.server = entry.name })
              resources;
          templates =
            List.map
              (fun (template : Mcp.resource_template) ->
                { template with Mcp.server = entry.name })
              templates;
        })
    resources

(* MCP.resources: unknown server is NotFound, unconnected is the
   empty catalog. *)
let resources registry ~server =
  match find registry server with
  | None -> Error (not_found server)
  | Some entry -> (
      ensure_ready registry entry;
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
      ensure_ready registry entry;
      match entry.connection with
      | None -> Ok None
      | Some connection ->
          let timeout = execution_timeout registry entry in
          let elicitation = elicitation_handler registry in
          (match connection with
           | Local_client client ->
               Mcp.read_resource ?elicitation ~timeout_ms:timeout client ~uri
           | Remote_client client ->
               Result.map_error Mcp_remote.error_to_string
                 (Mcp_remote.read_resource ?elicitation ~timeout_ms:timeout
                    client ~uri))
          |> Result.map
               (Option.map (fun (content : Mcp.resource_content) ->
                    { content with Mcp.server = entry.name })))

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

(* ---------- MCP Apps / Skills / Events (tool/mcp.ts) ---------- *)

type app_authorize =
  action:string ->
  resources:string list ->
  save:string list ->
  metadata:Json.t ->
  [ `Allow | `Declined | `Blocked of string ]

(* connection.ts recovering() for typed remote failures: reconnect
   once on session-expired/interrupted and retry; needs_auth ends
   the connection in needs_auth. *)
let recovering registry server operation =
  match operation server.connection with
  | Error
      (Mcp_remote.Session_expired _ | Mcp_remote.Request_interrupted _)
    as failure -> (
      match connect registry server with
      | Ok () -> (
          match server.connection with
          | Some _ -> operation server.connection
          | None -> failure)
      | Error _ -> failure)
  | Error (Mcp_remote.Needs_auth _ as error) ->
      server.status <- Mcp_remote.status_of_error error;
      Error error
  | result -> result

let app_call registry ~authorize ~server:server_name ~name ~input =
  if not registry.apps then Error "MCP Apps are not enabled"
  else
    match find registry server_name with
    | None ->
        Error
          (Printf.sprintf "MCP server %S has no tool %S its app can call"
             server_name name)
    | Some server -> (
        ensure_ready registry server;
        let tool =
          List.find_opt
            (fun (tool : Mcp.tool) ->
              tool.name = name
              && List.mem "app" (Mcp.app_view tool).Mcp.visibility)
            server.tools
        in
        match (tool, server.connection) with
        | Some tool, Some _ -> (
            let metadata =
              Json.Object [ ("input", input); ("app", Json.Bool true) ]
            in
            match
              authorize ~action:(effective_name tool) ~resources:[ "*" ]
                ~save:[ "*" ] ~metadata
            with
            | `Declined -> Error "The user declined the request"
            | `Blocked message -> Error message
            | `Allow ->
                let timeout = execution_timeout registry server in
                let elicitation = elicitation_handler registry in
                let operation connection =
                  match connection with
                  | Some (Local_client client) ->
                      Result.map_error
                        (fun message -> Mcp_remote.Rpc message)
                        (Mcp.tools_call ?elicitation ~timeout_ms:timeout client
                           ~name ~arguments:(Some input))
                  | Some (Remote_client client) ->
                      Mcp_remote.tools_call ?elicitation ~timeout_ms:timeout
                        client ~name ~arguments:(Some input)
                  | None -> Error (Mcp_remote.Rpc "MCP server is not connected")
                in
                (match recovering registry server operation with
                 | Ok result ->
                     Ok
                       (Json.Object
                          ([ ("isError", Json.Bool result.Mcp.is_error);
                             ("content", Json.Array result.Mcp.blocks) ]
                          @ (match result.Mcp.structured with
                             | Some structured ->
                                 [ ("structuredContent", structured) ]
                             | None -> [])
                          @
                          match result.Mcp.meta with
                          | Some meta -> [ ("_meta", meta) ]
                          | None -> []))
                 | Error error ->
                     Ok
                       (Json.Object
                          [
                            ("isError", Json.Bool true);
                            ( "content",
                              Json.Array
                                [
                                  Json.Object
                                    [
                                      ("type", Json.String "text");
                                      ( "text",
                                        Json.String
                                          (Mcp_remote.error_to_string error) );
                                    ];
                                ] );
                          ])))
        | _ ->
            Error
              (Printf.sprintf "MCP server %S has no tool %S its app can call"
                 server_name name))

let app_resource registry ~authorize ~server:server_name ~uri =
  if not registry.apps then Error "MCP Apps are not enabled"
  else
  match find registry server_name with
  | None -> Error (not_found server_name)
  | Some _server -> (
      let allowed =
        if
          String.length uri >= 5 && String.sub uri 0 5 = "ui://"
        then `Allow
        else
          authorize ~action:"opencode_read_mcp_resource"
            ~resources:[ server_name ^ ":" ^ uri ]
            ~save:[ server_name ^ ":*" ]
            ~metadata:(Json.Object [ ("server", Json.String server_name); ("uri", Json.String uri) ])
      in
      match allowed with
      | `Declined -> Error "The user declined the request"
      | `Blocked message -> Error message
      | `Allow -> (
          match read_resource registry ~server:server_name ~uri with
          | Ok (Some content) -> Ok content
          | Ok None ->
              Error
                (Printf.sprintf "MCP server %S offers no resources"
                   server_name)
          | Error _ as error -> error))

let skills registry =
  List.concat_map
    (fun server ->
      List.map (fun skill -> (server.name, skill)) server.skills)
    registry.servers

let get_skill registry ~server:server_name ~uri =
  match find registry server_name with
  | None -> Error (not_found server_name)
  | Some server -> (
      ensure_ready registry server;
      let timeout = catalog_timeout_of registry server in
      let operation connection =
        match connection with
        | Some (Local_client client) ->
            Result.map_error
              (fun message -> Mcp_remote.Rpc message)
              (Mcp.skills_get ~timeout_ms:timeout client ~uri)
        | Some (Remote_client client) ->
            Mcp_remote.skills_get ~timeout_ms:timeout client ~uri
        | None -> Error (Mcp_remote.Rpc "MCP server is not connected")
      in
      Result.map_error Mcp_remote.error_to_string
        (recovering registry server operation))

let read_skill registry ~server:server_name (skill : Mcp.skill) ?ref () =
  match find registry server_name with
  | None -> Error (`Failed (not_found server_name))
  | Some server -> (
      ensure_ready registry server;
      let timeout = execution_timeout registry server in
      match server.connection with
      | Some (Local_client client) ->
          Mcp.skills_read ~timeout_ms:timeout client skill ?ref ()
      | Some (Remote_client client) ->
          Mcp_remote.skills_read ~timeout_ms:timeout client skill ?ref ()
      | None -> Error (`Failed "MCP server is not connected"))

let events_list registry ~server:server_name =
  match find registry server_name with
  | None -> Error (not_found server_name)
  | Some server -> (
      ensure_ready registry server;
      let timeout = catalog_timeout_of registry server in
      let operation connection =
        match connection with
        | Some (Local_client client) ->
            Result.map_error
              (fun message -> Mcp_remote.Rpc message)
              (Mcp.events_list ~timeout_ms:timeout client)
        | Some (Remote_client client) ->
            Mcp_remote.events_list ~timeout_ms:timeout client
        | None -> Error (Mcp_remote.Rpc "MCP server is not connected")
      in
      Result.map_error Mcp_remote.error_to_string
        (recovering registry server operation))

let events_stream registry ~server:server_name ~name ?arguments ?cursor
    ?max_age_ms ~on_message () =
  match find registry server_name with
  | None -> Error (Mcp.Event_failed (not_found server_name))
  | Some server -> (
      ensure_ready registry server;
      let timeout = execution_timeout registry server in
      match server.connection with
      | Some (Local_client client) ->
          Mcp.events_stream ~timeout_ms:timeout client ~name ?arguments
            ?cursor ?max_age_ms ~on_message ()
      | Some (Remote_client client) ->
          Mcp_remote.events_stream ~timeout_ms:timeout client ~name
            ?arguments ?cursor ?max_age_ms ~on_message ()
      | None -> Error (Mcp.Event_failed "MCP server is not connected"))
