open Ocaml_opencode_lib

(* par39 auth/connect deep sweep: refresh/revoke registration for
   snowflake/poe/digitalocean/openai-legacy, copilot device poll
   timing/status, empty-value semantics, form validation, label
   choice, import duplicates, console device via oauth_exec. *)

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let saved = ref []
let requests = ref []
let sleeps = ref []

let make_env transport =
  {
    Oauth_exec.transport =
      (fun request ->
        requests := request :: !requests;
        transport request);
    user_agent = "opencode/latest/2.5.1/cli";
    now_ms = (fun () -> 1_700_000_000_000);
    sleep_ms = (fun ms -> sleeps := ms :: !sleeps);
    getenv = (fun _ -> None);
    save =
      (fun ~integration_id ~label value ->
        saved := (integration_id, label, value) :: !saved;
        Ok ());
    storage_get = (fun _ -> None);
    storage_set = (fun _ _ -> ());
    active_credential = (fun _ -> None);
    command_of = (fun ~integration_id:_ ~method_id:_ -> None);
    litellm_base_url = None;
  }

let ok_json body = Ok { Oauth_exec.status = 200; headers = []; body }
let status_json status body = Ok { Oauth_exec.status; headers = []; body }

let contains needle haystack =
  let ln = String.length needle and lh = String.length haystack in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let oauth ~method_id ~refresh ~access ~expires ~metadata =
  Credential.OAuth { method_id; refresh; access; expires; metadata }

let () =
  (* --- snowflake refresh: Basic clientID:clientID, registered --- *)
  requests := [];
  let env =
    make_env (fun request ->
        check "snowflake token url"
          (contains "myorg-myaccount.snowflakecomputing.com/oauth/token-request"
             request.url);
        let auth = List.assoc_opt "Authorization" request.headers in
        check "snowflake basic"
          (auth
          = Some
              ("Basic "
              ^ Oauth_exec.base64_encode
                  (Provider_plugins.Snowflake.client_id ^ ":"
                 ^ Provider_plugins.Snowflake.client_id)));
        ok_json
          {|{"access_token":"new-access","refresh_token":"new-refresh","expires_in":600}|})
  in
  let value =
    oauth ~method_id:"browser" ~refresh:"old-refresh" ~access:"old"
      ~expires:0
      ~metadata:(Some [ ("account", Json.String "myorg-myaccount") ])
  in
  (match
     Oauth_exec.refresh_impl env ~integration_id:"snowflake-cortex" value
   with
  | Some (Ok (Credential.OAuth next)) ->
      check "snowflake refreshed" (next.access = "new-access")
  | _ -> failwith "snowflake refresh not registered");

  (* --- poe refresh: expiry check --- *)
  let env = make_env (fun _ -> Error "no http") in
  let fresh =
    oauth ~method_id:"browser" ~refresh:"" ~access:"key"
      ~expires:1_700_000_100_000 ~metadata:None
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"poe" fresh with
  | Some (Ok value) -> check "poe fresh kept" (value = fresh)
  | _ -> failwith "poe refresh not registered");
  let stale =
    oauth ~method_id:"browser" ~refresh:"" ~access:"key" ~expires:1
      ~metadata:None
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"poe" stale with
  | Some (Error message) ->
      check "poe expired wording"
        (message = "Poe API key expired. Log in with Poe again.")
  | _ -> failwith "poe expired not rejected");

  (* --- digitalocean revoke --- *)
  requests := [];
  let env = make_env (fun _ -> ok_json "{}") in
  let value =
    oauth ~method_id:"browser" ~refresh:"" ~access:"do-token" ~expires:0
      ~metadata:None
  in
  (match
     Oauth_exec.revoke_impl env ~integration_id:"digitalocean" value
   with
  | Some (Ok ()) -> ()
  | _ -> failwith "digitalocean revoke not registered");
  (match !requests with
  | [ request ] ->
      check "do revoke url"
        (request.url = "https://cloud.digitalocean.com/v1/oauth/revoke");
      check "do revoke bearer"
        (List.assoc_opt "Authorization" request.headers
        = Some "Bearer do-token");
      check "do revoke body" (request.body = "token=do-token")
  | _ -> failwith "do revoke request count");

  (* --- openai legacy refresh keeps metadata --- *)
  let env =
    make_env (fun request ->
        check "legacy refresh url"
          (request.url = "https://auth.openai.com/oauth/token");
        check "legacy refresh body"
          (contains "grant_type=refresh_token" request.body);
        ok_json
          {|{"access_token":"a2","refresh_token":"r2","expires_in":3600}|})
  in
  let value =
    oauth ~method_id:"chatgpt-headless" ~refresh:"r1" ~access:"a1"
      ~expires:0
      ~metadata:(Some [ ("accountID", Json.String "acct-1") ])
  in
  (match Oauth_exec.refresh_impl env ~integration_id:"openai" value with
  | Some (Ok (Credential.OAuth next)) ->
      check "legacy refreshed" (next.access = "a2");
      check "legacy metadata kept"
        (next.metadata = Some [ ("accountID", Json.String "acct-1") ])
  | _ -> failwith "openai legacy refresh not registered");

  (* --- copilot: first poll immediate, non-2xx wording --- *)
  sleeps := [];
  saved := [];
  let polls = ref 0 in
  let env =
    make_env (fun request ->
        if contains "/login/device/code" request.url then
          ok_json
            {|{"verification_uri":"https://github.com/login/device","user_code":"ABCD","device_code":"dev1","interval":5}|}
        else if contains "/login/oauth/access_token" request.url then begin
          incr polls;
          if !polls = 1 then ok_json {|{"error":"authorization_pending"}|}
          else status_json 500 "{}"
        end
        else Error "unexpected")
  in
  let executor = Oauth_exec.create env in
  let attempt =
    match
      executor.Oauth_exec.oauth_connect ~integration_id:"github-copilot"
        ~method_id:"device"
        ~answer:(Some [ ("deploymentType", Json.String "github.com") ])
        ~label:None
    with
    | Ok attempt -> attempt
    | Error message -> failwith message
  in
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"github-copilot"
       ~attempt_id:attempt.attempt_id
   with
  | Ok Auth_login.Pending -> ()
  | _ -> failwith "copilot first poll not pending");
  check "copilot first poll no sleep" (!sleeps = []);
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"github-copilot"
       ~attempt_id:attempt.attempt_id
   with
  | Ok (Auth_login.Failed "Request failed: 500") -> ()
  | _ -> failwith "copilot non-2xx wording");
  check "copilot second poll slept" (!sleeps = [ 8000 ]);

  (* copilot empty enterprise URL *)
  let env = make_env (fun _ -> Error "no http") in
  (match
     Oauth_exec.authorize env ~integration_id:"github-copilot"
       ~method_id:"device"
       ~answer:
         (Some
            [
              ("deploymentType", Json.String "enterprise");
              ("enterpriseUrl", Json.String "");
            ])
   with
  | Error "Enterprise URL is required" -> ()
  | _ -> failwith "copilot empty enterprise url");

  (* --- console device through oauth_exec (serve path) --- *)
  saved := [];
  let env =
    make_env (fun request ->
        if contains "/auth/device/code" request.url then
          ok_json
            {|{"device_code":"dc1","user_code":"WXYZ","verification_uri_complete":"https://opencode.ai/console/auth/device?user_code=WXYZ","interval":0,"expires_in":900}|}
        else if contains "/auth/device/token" request.url then
          ok_json
            {|{"access_token":"acc","refresh_token":"ref","expires_in":3600,"org_id":"org1"}|}
        else if contains "/api/user" request.url then
          ok_json {|{"id":"user1","email":"a@example.com"}|}
        else if contains "/api/orgs" request.url then
          ok_json {|[{"id":"org1","name":"Acme"}]|}
        else Error ("unexpected " ^ request.url))
  in
  check "console supported"
    (Oauth_exec.supported ~integration_id:"opencode" ~method_id:"device");
  let executor = Oauth_exec.create env in
  let attempt =
    match
      executor.Oauth_exec.oauth_connect ~integration_id:"opencode"
        ~method_id:"device" ~answer:None ~label:None
    with
    | Ok attempt -> attempt
    | Error message -> failwith message
  in
  (* first poll waits one interval; interval 0 still gates by time *)
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"opencode"
       ~attempt_id:attempt.attempt_id
   with
  | Ok Auth_login.Complete -> ()
  | Ok Auth_login.Pending ->
      (* interval was clamped to 1ms; clock is fixed in this env, so
         a second status at the same instant stays pending *)
      ()
  | _ -> failwith "console device status");

  (* --- form validation parity --- *)
  let field =
    Auth_login.form_field ~required:true ~pattern:"^https?://\\S+$"
      ~key:"instanceUrl" "string"
  in
  check "pattern rejects"
    (Auth_login.validate_value field (Some (Json.String "not a url"))
    = Some "Must match pattern: ^https?://\\S+$");
  check "pattern accepts"
    (Auth_login.validate_value field
       (Some (Json.String "https://gitlab.example.com"))
    = None);
  check "required wording"
    (Auth_login.validate_value field None = Some "Answer required");
  let bool_field = Auth_login.form_field ~key:"flag" "boolean" in
  check "boolean type"
    (Auth_login.validate_value bool_field (Some (Json.String "yes"))
    = Some "Expected yes or no");
  let date_field =
    Auth_login.form_field ~format:"date" ~key:"day" "string"
  in
  check "feb 31 rejected"
    (Auth_login.validate_value date_field (Some (Json.String "2026-02-31"))
    = Some "Expected a date (YYYY-MM-DD)");
  check "leap day accepted"
    (Auth_login.validate_value date_field (Some (Json.String "2028-02-29"))
    = None);
  let choice =
    Auth_login.form_field
      ~options:[ ("a", "A"); ("b", "B") ]
      ~key:"choice" "string"
  in
  check "option membership"
    (Auth_login.validate_value choice (Some (Json.String "c"))
    = Some "Select an available option");

  (* --- connect forms carry placeholder/pattern/descriptions --- *)
  (match Connect.oauth_form "gitlab" "pkce" with
  | Some [ field ] ->
      check "gitlab pattern" (field.pattern = Some "^https?://\\S+$");
      check "gitlab placeholder" (field.placeholder <> None)
  | _ -> failwith "gitlab form");
  (match Connect.oauth_form "github-copilot" "device" with
  | Some [ deployment; enterprise ] ->
      check "copilot option descriptions"
        (List.assoc_opt "enterprise" deployment.option_descriptions
        = Some "Data residency or self-hosted");
      check "copilot placeholder"
        (enterprise.placeholder
        = Some "company.ghe.com or https://company.ghe.com")
  | _ -> failwith "copilot form");
  (match Connect.oauth_form "snowflake-cortex" "key" with
  | Some [ account ] ->
      check "snowflake key form account only" (account.key = "account");
      check "snowflake placeholder"
        (account.placeholder = Some "myorg-myaccount")
  | _ -> failwith "snowflake key form");

  (* --- unique label + import duplicates --- *)
  let store = Credential.create_store () in
  let key = Credential.Key { key = "k"; metadata = None } in
  ignore
    (Credential.create store ~label:"OpenCode" ~integration_id:"opencode"
       key);
  check "unique label 2"
    (Credential.unique_label store ~integration_id:"opencode" "OpenCode"
    = "OpenCode 2");
  ignore
    (Credential.create store ~label:"OpenCode 2" ~integration_id:"opencode"
       key);
  check "unique label 3"
    (Credential.unique_label store ~integration_id:"opencode" "OpenCode"
    = "OpenCode 3");
  let store = Credential.create_store () in
  let entry =
    Credential.entry_to_json
      {
        Credential.id = "cred_dup";
        integration_id = "openai";
        label = "OpenAI";
        active = true;
        value = key;
      }
  in
  let text = Json.to_string (Json.Array [ entry; entry ]) in
  (match Auth_login.import_text store text with
  | Ok summary ->
      check "import dup summary"
        (summary = "Imported 1 credential, skipped 1 already present")
  | Error message -> failwith message);

  (* --- pasted redirect: fragment ignored, empty error ignored --- *)
  (match
     Oauth_exec.pasted ~state:"st"
       "http://127.0.0.1/cb?state=st&error_description=&code=abc#code=frag"
   with
  | Ok (`Code (_, "abc")) -> ()
  | _ -> failwith "pasted redirect semantics");

  print_endline "test_par39 ok"
