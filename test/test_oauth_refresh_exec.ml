open Ocaml_opencode_lib

(* Generic OAuth refresh/revoke dispatch + credential resolve/remove
   wiring (integration.ts connection.resolve/remove), mock transport. *)

let requests = ref []
let storage = ref []

let make_env transport =
  {
    Oauth_exec.transport =
      (fun request ->
        requests := request :: !requests;
        transport request);
    user_agent = "opencode/latest/2.5.1/cli";
    now_ms = (fun () -> 1_700_000_000_000);
    sleep_ms = (fun _ -> ());
    getenv = (fun _ -> None);
    save = (fun ~integration_id:_ ~label:_ _ -> Ok ());
    storage_get = (fun key -> List.assoc_opt key !storage);
    storage_set =
      (fun key value ->
        storage := (key, value) :: List.remove_assoc key !storage);
    active_credential = (fun _ -> None);
    command_of = (fun ~integration_id:_ ~method_id:_ -> None);
    litellm_base_url = None;
  }

let ok body = Ok { Oauth_exec.status = 200; headers = []; body }
let err status body = Ok { Oauth_exec.status; headers = []; body }

let contains needle haystack =
  let ln = String.length needle and lh = String.length haystack in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let oauth ~method_id ?metadata ~refresh ~access ~expires () =
  Credential.OAuth { method_id; refresh; access; expires; metadata }

let access_of = function
  | Credential.OAuth { access; _ } -> access
  | _ -> ""

let () =
  (* xai refresh + revoke *)
  requests := [];
  let env =
    make_env (fun request ->
        if contains "/token" request.url then
          ok {|{"access_token":"xa2","refresh_token":"xr2","expires_in":3600}|}
        else if contains "/revoke" request.url then ok ""
        else Error ("unexpected " ^ request.url))
  in
  let value =
    oauth ~method_id:"device" ~refresh:"xr1" ~access:"xa1" ~expires:1 ()
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"xai" value with
  | Some (Ok refreshed) -> assert (access_of refreshed = "xa2")
  | _ -> assert false);
  assert (contains "grant_type=refresh_token" (List.hd !requests).body);
  (match Oauth_exec.revoke_impl env ~integration_id:"xai" value with
  | Some (Ok ()) -> ()
  | _ -> assert false);
  assert (contains "token_type_hint=refresh_token" (List.hd !requests).body);
  (* copilot: no implementation, as in the original *)
  assert (
    Oauth_exec.refresh_impl env ~integration_id:"github-copilot"
      (oauth ~method_id:"device" ~refresh:"gho" ~access:"gho" ~expires:0 ())
    = None);
  (* gitlab refresh failure wording + revoke *)
  let env =
    make_env (fun request ->
        if contains "/oauth/token" request.url then
          err 400 {|{"error":"invalid_grant","error_description":"bad"}|}
        else if contains "/oauth/revoke" request.url then err 500 ""
        else Error "unexpected")
  in
  let value =
    oauth ~method_id:"pkce" ~refresh:"gr1" ~access:"ga1" ~expires:1
      ~metadata:
        [ ("instanceUrl", Json.String "https://gitlab.example.com") ]
      ()
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"gitlab" value with
  | Some (Error message) ->
      assert (contains "Sign in to GitLab again" message)
  | _ -> assert false);
  (match Oauth_exec.revoke_impl env ~integration_id:"gitlab" value with
  | Some (Error message) ->
      assert (message = "GitLab revocation failed: HTTP 500")
  | _ -> assert false);
  (* chatgpt invalid_grant records expired client *)
  storage := [];
  let env =
    make_env (fun _ -> err 400 {|{"error":"invalid_grant"}|})
  in
  let value =
    oauth ~method_id:"chatgpt-token-sharing" ~refresh:"cr1" ~access:"ca1"
      ~expires:1
      ~metadata:[ ("clientID", Json.String "client-1") ]
      ()
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"openai" value with
  | Some (Error message) ->
      assert (contains "expired or was revoked" message)
  | _ -> assert false);
  assert (
    List.assoc_opt "chatgpt-expired-clients" !storage
    = Some (Json.Array [ Json.String "client-1" ]));
  (* litellm missing sign-in details *)
  let value =
    oauth ~method_id:"browser" ~refresh:"lr1" ~access:"la1" ~expires:1 ()
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"litellm" value with
  | Some (Error message) -> assert (contains "missing its LiteLLM" message)
  | _ -> assert false);
  assert (
    Oauth_exec.revoke_impl env ~integration_id:"litellm" value
    = Some (Ok ()));
  (* console refresh invalid_grant -> signed out; revoke shape *)
  requests := [];
  let env =
    make_env (fun request ->
        if contains "/auth/device/token" request.url then
          err 400 {|{"error":"invalid_grant"}|}
        else if contains "/auth/oauth/revoke" request.url then ok ""
        else Error "unexpected")
  in
  let value =
    oauth ~method_id:"device" ~refresh:"or1" ~access:"oa1" ~expires:1 ()
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"opencode" value with
  | Some (Error message) ->
      assert (message = "Reconnect OpenCode Console to continue.")
  | _ -> assert false);
  (match Oauth_exec.revoke_impl env ~integration_id:"opencode" value with
  | Some (Ok ()) -> ()
  | _ -> assert false);
  assert (contains "opencode.ai/console/auth/oauth/revoke" (List.hd !requests).url);
  (* resolve: expiring xai credential refreshed through store + lock *)
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"xai"
      (oauth ~method_id:"device" ~refresh:"xr1" ~access:"xa1"
         ~expires:1_700_000_000_000 ())
  in
  let env =
    make_env (fun _ ->
        ok {|{"access_token":"xa2","refresh_token":"xr2","expires_in":3600}|})
  in
  (match Oauth_exec.resolve_credential env store ~id:entry.id () with
  | Ok (Some resolved) -> assert (access_of resolved = "xa2")
  | _ -> assert false);
  (match Credential.get store entry.id with
  | Some stored -> assert (access_of stored.value = "xa2")
  | None -> assert false);
  (* resolve: not expiring -> no request *)
  requests := [];
  (match Oauth_exec.resolve_credential env store ~id:entry.id () with
  | Ok (Some _) -> assert (!requests = [])
  | _ -> assert false);
  (* remove: revoke best-effort, local removal even on failure *)
  let env = make_env (fun _ -> err 500 "") in
  ignore (Oauth_exec.remove_credential env store ~id:entry.id);
  assert (Credential.get store entry.id = None);
  print_endline "test_oauth_refresh_exec ok"
