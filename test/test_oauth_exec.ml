open Ocaml_opencode_lib

(* Mock-transport tests for Oauth_exec: device flows, loopback code
   flows via pasted redirect + real loopback HTTP, command methods. *)

let saved = ref []
let storage = ref []
let requests = ref []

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
    save =
      (fun ~integration_id ~label value ->
        saved := (integration_id, label, value) :: !saved;
        Ok ());
    storage_get = (fun key -> List.assoc_opt key !storage);
    storage_set =
      (fun key value ->
        storage := (key, value) :: List.remove_assoc key !storage);
    active_credential = (fun _ -> None);
    command_of =
      (fun ~integration_id ~method_id ->
        match (integration_id, method_id) with
        | "wellknown", "login" ->
            Some [ "/bin/sh"; "-c"; "echo progress >&2; echo secret-key" ]
        | "wellknown", "fail" ->
            Some [ "/bin/sh"; "-c"; "echo nope >&2; exit 3" ]
        | "wellknown", "empty" -> Some [ "/bin/true" ]
        | _ -> None);
    litellm_base_url = None;
  }

let ok_json body = Ok { Oauth_exec.status = 200; headers = []; body }
let err_json status body = Ok { Oauth_exec.status; headers = []; body }

let contains needle haystack =
  let ln = String.length needle and lh = String.length haystack in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let last_saved integration_id =
  List.find_opt (fun (id, _, _) -> id = integration_id) !saved

let () =
  (* --- copilot device: pending -> token -> entitlement ok --- *)
  saved := [];
  requests := [];
  let polls = ref 0 in
  let env =
    make_env (fun request ->
        if contains "/login/device/code" request.url then
          ok_json
            {|{"verification_uri":"https://github.com/login/device","user_code":"ABCD-1234","device_code":"dev1","interval":5}|}
        else if contains "/login/oauth/access_token" request.url then begin
          incr polls;
          if !polls = 1 then ok_json {|{"error":"authorization_pending"}|}
          else ok_json {|{"access_token":"gho_token"}|}
        end
        else if contains "copilot_internal/user" request.url then
          ok_json
            {|{"chat_enabled":true,"endpoints":{"api":"https://api.example.com/"}}|}
        else Error ("unexpected " ^ request.url))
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
  assert (attempt.Auth_login.instructions = "Enter code: ABCD-1234");
  assert (attempt.url = "https://github.com/login/device");
  assert (not attempt.paste);
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"github-copilot"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Pending -> ()
   | _ -> assert false);
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"github-copilot"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Complete -> ()
   | _ -> assert false);
  (match last_saved "github-copilot" with
   | Some
       ( _,
         _,
         Credential.OAuth { method_id = "device"; access = "gho_token"; expires = 0; metadata = Some metadata; _ } ) ->
       assert (List.assoc_opt "apiEndpoint" metadata = Some (Json.String "https://api.example.com"))
   | _ -> assert false);

  (* copilot enterprise without URL *)
  (match
     executor.Oauth_exec.oauth_connect ~integration_id:"github-copilot"
       ~method_id:"device"
       ~answer:(Some [ ("deploymentType", Json.String "enterprise") ])
       ~label:None
   with
   | Error "Enterprise URL is required" -> ()
   | _ -> assert false);

  (* --- xai device: slow_down then token --- *)
  saved := [];
  let polls = ref 0 in
  let env =
    make_env (fun request ->
        if contains "/device/code" request.url then begin
          assert (contains "referrer=opencode" request.body);
          ok_json
            {|{"device_code":"d1","user_code":"U1","verification_uri":"https://auth.x.ai/device","verification_uri_complete":"https://auth.x.ai/device?code=U1","expires_in":600,"interval":5}|}
        end
        else begin
          incr polls;
          if !polls = 1 then
            err_json 400 {|{"error":"slow_down"}|}
          else
            ok_json
              {|{"access_token":"at","refresh_token":"rt","expires_in":3600}|}
        end)
  in
  let executor = Oauth_exec.create env in
  let attempt =
    Result.get_ok
      (executor.Oauth_exec.oauth_connect ~integration_id:"xai"
         ~method_id:"device" ~answer:None ~label:None)
  in
  assert (attempt.url = "https://auth.x.ai/device?code=U1");
  assert (
    attempt.instructions
    = "Open https://auth.x.ai/device on any device and enter code: U1");
  assert (attempt.expires_ms = 1_700_000_000_000 + 600_000);
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"xai"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Pending -> ()
   | _ -> assert false);
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"xai"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Complete -> ()
   | _ -> assert false);
  (match last_saved "xai" with
   | Some (_, _, Credential.OAuth { access = "at"; refresh = "rt"; _ }) -> ()
   | _ -> assert false);

  (* xai denied *)
  let env =
    make_env (fun request ->
        if contains "/device/code" request.url then
          ok_json
            {|{"device_code":"d1","user_code":"U1","verification_uri":"https://auth.x.ai/device"}|}
        else err_json 400 {|{"error":"access_denied"}|})
  in
  let executor = Oauth_exec.create env in
  let attempt =
    Result.get_ok
      (executor.Oauth_exec.oauth_connect ~integration_id:"xai"
         ~method_id:"device" ~answer:None ~label:None)
  in
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"xai"
       ~attempt_id:attempt.attempt_id
   with
   | Ok (Auth_login.Failed "xAI device authorization was denied") -> ()
   | _ -> assert false);

  (* --- gitlab pkce via pasted redirect --- *)
  saved := [];
  requests := [];
  let env =
    make_env (fun request ->
        assert (contains "https://gitlab.com/oauth/token" request.url);
        assert (contains "grant_type=authorization_code" request.body);
        assert (contains "code_verifier=" request.body);
        ok_json
          {|{"access_token":"gl-at","refresh_token":"gl-rt","expires_in":7200}|})
  in
  let executor = Oauth_exec.create env in
  let attempt =
    Result.get_ok
      (executor.Oauth_exec.oauth_connect ~integration_id:"gitlab"
         ~method_id:"pkce"
         ~answer:(Some [ ("instanceUrl", Json.String "https://gitlab.com") ])
         ~label:None)
  in
  assert (contains "https://gitlab.com/oauth/authorize?" attempt.url);
  assert (contains "code_challenge_method=S256" attempt.url);
  assert attempt.paste;
  let state =
    Oauth_exec.query_params attempt.url |> List.assoc "state"
  in
  (* wrong state paste rejects only the paste *)
  (match
     executor.Oauth_exec.oauth_complete ~integration_id:"gitlab"
       ~attempt_id:attempt.attempt_id
       ~code:"http://127.0.0.1:8080/callback?code=x&state=wrong"
   with
   | Error "This URL belongs to a different sign-in" -> ()
   | _ -> assert false);
  Result.get_ok
    (executor.Oauth_exec.oauth_complete ~integration_id:"gitlab"
       ~attempt_id:attempt.attempt_id
       ~code:
         ("http://127.0.0.1:8080/callback?code=abc&state=" ^ state));
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"gitlab"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Complete -> ()
   | _ -> assert false);
  (match last_saved "gitlab" with
   | Some (_, Some "gitlab.com", Credential.OAuth { access = "gl-at"; metadata = Some metadata; _ })
     when List.assoc_opt "instanceUrl" metadata
          = Some (Json.String "https://gitlab.com") ->
      ()
   | _ -> assert false);

  (* gitlab self-managed without client id override *)
  (match
     executor.Oauth_exec.oauth_connect ~integration_id:"gitlab"
       ~method_id:"pkce"
       ~answer:
         (Some [ ("instanceUrl", Json.String "https://git.example.com") ])
       ~label:None
   with
   | Error message -> assert (contains "only exists on gitlab.com" message)
   | Ok _ -> assert false);

  (* --- poe via real loopback HTTP --- *)
  saved := [];
  let env =
    make_env (fun request ->
        assert (contains "api.poe.com/token" request.url);
        ok_json {|{"api_key":"poe-key","api_key_expires_in":3600}|})
  in
  let executor = Oauth_exec.create env in
  let attempt =
    Result.get_ok
      (executor.Oauth_exec.oauth_connect ~integration_id:"poe"
         ~method_id:"browser" ~answer:None ~label:None)
  in
  let params = Oauth_exec.query_params attempt.url in
  let redirect = List.assoc "redirect_uri" params in
  let state = List.assoc "state" params in
  let callback = redirect ^ "?code=poe-code&state=" ^ state in
  let host_port =
    let rest = String.sub redirect 7 (String.length redirect - 7) in
    String.sub rest 0 (String.index rest '/')
  in
  let port =
    int_of_string
      (String.sub host_port (String.index host_port ':' + 1)
         (String.length host_port - String.index host_port ':' - 1))
  in
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  let path =
    String.sub callback (String.length "http://" + String.length host_port)
      (String.length callback - String.length "http://" - String.length host_port)
  in
  let request =
    Printf.sprintf "GET %s HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\n\r\n" path
  in
  ignore (Unix.write sock (Bytes.of_string request) 0 (String.length request));
  (* status poll drives the exchange and answers the browser *)
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"poe"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Complete -> ()
   | _ -> assert false);
  let chunk = Bytes.create 8192 in
  let n = Unix.read sock chunk 0 (Bytes.length chunk) in
  let response = Bytes.sub_string chunk 0 n in
  assert (contains "200" response);
  assert (contains "connected to Poe" response);
  Unix.close sock;
  (match last_saved "poe" with
   | Some (_, _, Credential.OAuth { access = "poe-key"; refresh = ""; _ }) -> ()
   | _ -> assert false);

  (* --- openai headless device --- *)
  saved := [];
  let polls = ref 0 in
  let env =
    make_env (fun request ->
        if contains "deviceauth/usercode" request.url then
          ok_json {|{"device_auth_id":"da1","user_code":"UC1","interval":"5"}|}
        else if contains "deviceauth/token" request.url then begin
          incr polls;
          if !polls = 1 then err_json 404 "{}"
          else ok_json {|{"authorization_code":"ac1","code_verifier":"v1"}|}
        end
        else if contains "/oauth/token" request.url then
          ok_json
            {|{"access_token":"oa-at","refresh_token":"oa-rt","expires_in":3600,"id_token":"x.e30.y"}|}
        else Error ("unexpected " ^ request.url))
  in
  let executor = Oauth_exec.create env in
  let attempt =
    Result.get_ok
      (executor.Oauth_exec.oauth_connect ~integration_id:"openai"
         ~method_id:"chatgpt-headless" ~answer:None ~label:None)
  in
  assert (attempt.instructions = "Enter code: UC1");
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"openai"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Pending -> ()
   | _ -> assert false);
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"openai"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Complete -> ()
   | _ -> assert false);

  (* --- snowflake paste --- *)
  saved := [];
  let env =
    make_env (fun request ->
        assert (contains "myorg-myaccount.snowflakecomputing.com/oauth/token-request" request.url);
        ok_json {|{"access_token":"sf-at","refresh_token":"sf-rt","expires_in":600}|})
  in
  let executor = Oauth_exec.create env in
  let attempt =
    Result.get_ok
      (executor.Oauth_exec.oauth_connect ~integration_id:"snowflake-cortex"
         ~method_id:"browser"
         ~answer:(Some [ ("account", Json.String "myorg-myaccount") ])
         ~label:None)
  in
  let state = Oauth_exec.query_params attempt.url |> List.assoc "state" in
  Result.get_ok
    (executor.Oauth_exec.oauth_complete ~integration_id:"snowflake-cortex"
       ~attempt_id:attempt.attempt_id
       ~code:("http://127.0.0.1/?code=sf-code&state=" ^ state));
  (match
     executor.Oauth_exec.oauth_status ~integration_id:"snowflake-cortex"
       ~attempt_id:attempt.attempt_id
   with
   | Ok Auth_login.Complete -> ()
   | _ -> assert false);

  (* --- command methods --- *)
  saved := [];
  let env = make_env (fun _ -> Error "no http") in
  let executor = Oauth_exec.create env in
  let started =
    Result.get_ok
      (executor.Oauth_exec.command_connect ~integration_id:"wellknown"
         ~method_id:"login")
  in
  let rec wait_command () =
    match
      executor.Oauth_exec.command_status ~integration_id:"wellknown"
        ~attempt_id:started.Auth_login.command_attempt_id
    with
    | Ok (Auth_login.Command_pending _) ->
        Unix.sleepf 0.05;
        wait_command ()
    | other -> other
  in
  (match wait_command () with
   | Ok Auth_login.Command_complete -> ()
   | _ -> assert false);
  (match last_saved "wellknown" with
   | Some (_, _, Credential.Key { key = "secret-key"; _ }) -> ()
   | _ -> assert false);
  let started =
    Result.get_ok
      (executor.Oauth_exec.command_connect ~integration_id:"wellknown"
         ~method_id:"fail")
  in
  let rec wait_fail () =
    match
      executor.Oauth_exec.command_status ~integration_id:"wellknown"
        ~attempt_id:started.Auth_login.command_attempt_id
    with
    | Ok (Auth_login.Command_pending _) ->
        Unix.sleepf 0.05;
        wait_fail ()
    | other -> other
  in
  (match wait_fail () with
   | Ok (Auth_login.Command_failed "nope") -> ()
   | _ -> assert false);
  (match
     executor.Oauth_exec.command_connect ~integration_id:"wellknown"
       ~method_id:"missing"
   with
   | Error "Command method not found: wellknown/missing" -> ()
   | _ -> assert false);
  (match
     executor.Oauth_exec.oauth_connect ~integration_id:"nope"
       ~method_id:"browser" ~answer:None ~label:None
   with
   | Error "OAuth method not found: nope/browser" -> ()
   | _ -> assert false);

  (* --- dpop proof shape (openssl) --- *)
  (match Oauth_exec.dpop_generate () with
   | Ok key -> (
       match
         Oauth_exec.dpop_proof ~key ~url:"https://oauth2.googleapis.com/token"
           ~jti:"test-jti" ~iat:1_700_000_000 ~nonce:None
       with
       | Ok proof ->
           let parts = String.split_on_char '.' proof in
           assert (List.length parts = 3);
           let header =
             Oauth_exec.base64url_decode (List.nth parts 0)
           in
           assert (contains "\"typ\":\"dpop+jwt\"" header);
           assert (contains "\"alg\":\"ES256\"" header)
       | Error message -> failwith message)
   | Error message -> failwith message);

  print_endline "test_oauth_exec ok"
