(* Refresh wiring: runner credential resolution goes through
   Oauth_exec.resolve_credential (Integration.connection.resolve)
   and logout removal through Oauth_exec.remove_credential
   (Integration.connection.remove: revoke first, best-effort,
   then remove local). Mock transport only; no real network. *)

open Ocaml_opencode_lib

let now = int_of_float (Unix.gettimeofday () *. 1000.)

let requests = ref []

let respond status body : Oauth_exec.http_response =
  { status; headers = []; body }

let env transport : Oauth_exec.env =
  {
    transport =
      (fun request ->
        requests := request :: !requests;
        transport request);
    user_agent = "opencode/latest/2.5.1/cli";
    now_ms = (fun () -> now);
    sleep_ms = (fun _ -> ());
    getenv = (fun _ -> None);
    save = (fun ~integration_id:_ ~label:_ _ -> Ok ());
    storage_get = (fun _ -> None);
    storage_set = (fun _ _ -> ());
    active_credential = (fun _ -> None);
    command_of = (fun ~integration_id:_ ~method_id:_ -> None);
    litellm_base_url = None;
  }

let oauth ~expires access =
  Credential.OAuth
    {
      method_id = "device";
      refresh = "refresh-old";
      access;
      expires;
      metadata = None;
    }

let access_of = function
  | Credential.OAuth { access; _ } -> access
  | _ -> assert false

let () =
  (* Expiring opencode device credential: runner resolution
     refreshes, uses the new access token, updates the store and
     persists through the callback. *)
  requests := [];
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (oauth ~expires:(now + 60_000) "access-old")
  in
  let persisted = ref [] in
  let config =
    Runner_provider.create ~catalog:[] ~credentials:store
      ~oauth_env:
        (env (fun _ ->
             Ok
               (respond 200
                  {|{"access_token":"access-new","refresh_token":"refresh-new","expires_in":3600}|})))
      ~persist_credential:(fun id value ->
        persisted := (id, value) :: !persisted;
        Ok ())
      ()
  in
  (match Runner_provider.resolved_credential_value config entry with
   | Ok value -> assert (access_of value = "access-new")
   | Error _ -> assert false);
  assert (List.length !requests = 1);
  (match !requests with
   | [ request ] ->
       assert (request.Oauth_exec.meth = "POST");
       assert (
         let url = request.url in
         String.length url >= 18
         && String.sub url (String.length url - 18) 18
            = "/auth/device/token")
   | _ -> assert false);
  (match Credential.get store entry.id with
   | Some stored -> assert (access_of stored.value = "access-new")
   | None -> assert false);
  (match !persisted with
   | [ (id, value) ] ->
       assert (id = entry.id && access_of value = "access-new")
   | _ -> assert false);

  (* Not expiring: stored value as-is, no transport, no persist. *)
  requests := [];
  persisted := [];
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (oauth ~expires:(now + 3_600_000) "access-live")
  in
  let config =
    Runner_provider.create ~catalog:[] ~credentials:store
      ~oauth_env:(env (fun _ -> Error "must not be called"))
      ~persist_credential:(fun id value ->
        persisted := (id, value) :: !persisted;
        Ok ())
      ()
  in
  (match Runner_provider.resolved_credential_value config entry with
   | Ok value -> assert (access_of value = "access-live")
   | Error _ -> assert false);
  assert (!requests = [] && !persisted = []);

  (* No refresh implementation for the method: stored value as-is
     even when expiring (connection.resolve). *)
  requests := [];
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (Credential.OAuth
         {
           method_id = "browser";
           refresh = "refresh-old";
           access = "access-old";
           expires = now - 1;
           metadata = None;
         })
  in
  let config =
    Runner_provider.create ~catalog:[] ~credentials:store
      ~oauth_env:(env (fun _ -> Error "must not be called"))
      ()
  in
  (match Runner_provider.resolved_credential_value config entry with
   | Ok value -> assert (access_of value = "access-old")
   | Error _ -> assert false);
  assert (!requests = []);

  (* Refresh failure surfaces as provider.auth, stored row kept. *)
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (oauth ~expires:(now - 1) "access-old")
  in
  let config =
    Runner_provider.create ~catalog:[] ~credentials:store
      ~oauth_env:(env (fun _ -> Ok (respond 500 "{}")))
      ()
  in
  (match Runner_provider.resolved_credential_value config entry with
   | Error error ->
       assert (error.error.Message.type_ = "provider.auth");
       assert (error.error.Message.message = "Request failed: 500")
   | Ok _ -> assert false);
  assert (Credential.get store entry.id <> None);

  (* Logout removal: revoke first, then local row gone. *)
  requests := [];
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (oauth ~expires:(now + 3_600_000) "access-live")
  in
  let removed =
    Oauth_exec.remove_credential
      (env (fun _ -> Ok (respond 200 "")))
      store ~id:entry.id
  in
  assert removed;
  assert (Credential.get store entry.id = None);
  (match !requests with
   | [ request ] ->
       assert (request.Oauth_exec.meth = "POST");
       assert (
         let url = request.url in
         String.length url >= 18
         && String.sub url (String.length url - 18) 18
            = "/auth/oauth/revoke")
   | _ -> assert false);

  (* Revoke failure is best-effort: local removal still happens. *)
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (oauth ~expires:(now + 3_600_000) "access-live")
  in
  let removed =
    Oauth_exec.remove_credential
      (env (fun _ -> Error "network down"))
      store ~id:entry.id
  in
  assert removed;
  assert (Credential.get store entry.id = None);

  (* Key credential: no revoke request, row removed. *)
  requests := [];
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"openai"
      (Credential.Key { key = "sk-test"; metadata = None })
  in
  let removed =
    Oauth_exec.remove_credential
      (env (fun _ -> Error "must not be called"))
      store ~id:entry.id
  in
  assert removed;
  assert (!requests = []);
  assert (Credential.get store entry.id = None);

  print_endline "test_refresh_wire ok"
