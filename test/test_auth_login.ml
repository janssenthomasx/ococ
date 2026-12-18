open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let expect_error name expected = function
  | Error message -> check name (message = expected)
  | Ok _ -> failwith ("expected error: " ^ name)

let cred id label =
  Auth_models.Credential_connection
    { id; label; method_name = "key"; status = None; identity = None }

let integration ?(source = None) ?(connections = []) id name methods =
  {
    Auth_login.id;
    name;
    metadata_source = source;
    experimental_status = None;
    methods;
    connections;
  }

let key_method = Auth_login.Key_method { label = None; form = None }

let oauth_method =
  Auth_login.OAuth_method { id = "oauth"; label = "Browser"; form = None }

let events = ref []

let base_client integrations =
  {
    Auth_login.load_integrations = (fun () -> Ok integrations);
    wellknown_add = (fun _ -> Ok ());
    connect_key = (fun ~integration_id:_ ~key:_ ~answer:_ -> Ok ());
    connect_external =
      (fun ~integration_id:_ ~method_id:_ ~answer:_ -> Ok ());
    oauth_connect =
      (fun ~integration_id:_ ~method_id:_ ~answer:_ ~label:_ ->
        Error "not implemented");
    oauth_status = (fun ~integration_id:_ ~attempt_id:_ -> Ok Auth_login.Complete);
    oauth_complete = (fun ~integration_id:_ ~attempt_id:_ ~code:_ -> Ok ());
    oauth_cancel = (fun ~integration_id:_ ~attempt_id:_ -> ());
    command_connect =
      (fun ~integration_id:_ ~method_id:_ -> Error "not implemented");
    command_status =
      (fun ~integration_id:_ ~attempt_id:_ -> Ok Auth_login.Command_complete);
    command_cancel = (fun ~integration_id:_ ~attempt_id:_ -> ());
    select_integration = (fun _ -> Error "no picker");
    select_method = (fun _ -> Error "no picker");
    prompt_secret = (fun _ -> Ok "sk-test");
    prompt_code = (fun _ -> Ok "code-1");
    prompt_field = (fun _ -> Error "no field prompt");
    sleep_ms = (fun _ -> ());
    emit = (fun event -> events := event :: !events);
  }

let input ?target ?method_target ?(answers = []) ?(interactive = true) () =
  {
    Auth_login.target;
    method_target;
    answers;
    interactive;
  }

let () =
  (* resolve integration/method wording *)
  let openai = integration "openai" "OpenAI" [ oauth_method; key_method ] in
  let anthropic = integration "anthropic" "Anthropic" [ key_method ] in
  (match Auth_login.resolve_integration [ openai ] "openai/" with
   | Ok found -> check "trailing slash" (found.id = "openai")
   | Error _ -> failwith "resolve id");
  (match Auth_login.resolve_integration [ openai ] "OPENAI" with
   | Ok found -> check "name ci" (found.id = "openai")
   | Error _ -> failwith "resolve name");
  expect_error "not found" "Integration not found: nope"
    (Auth_login.resolve_integration [ openai ] "nope");
  let dup1 = integration "a" "Same" [ key_method ] in
  let dup2 = integration "b" "same" [ key_method ] in
  expect_error "ambiguous" "Integration name \"Same\" is ambiguous: a, b"
    (Auth_login.resolve_integration [ dup1; dup2 ] "Same");
  (* connect methods: env dropped, key last *)
  let mixed =
    integration "x" "X"
      [ key_method; Auth_login.Env_method { names = [ "X_KEY" ] }; oauth_method ]
  in
  check "connect order"
    (List.map Auth_login.method_id (Auth_login.connect_methods mixed)
    = [ "oauth"; "key" ]);
  expect_error "method not found"
    "Authentication method not found: nope. Available: oauth, key"
    (Auth_login.resolve_method (Auth_login.connect_methods openai) "nope");
  (match Auth_login.resolve_method (Auth_login.connect_methods openai) "browser" with
   | Ok method_ -> check "method by label" (Auth_login.method_id method_ = "oauth")
   | Error _ -> failwith "method label");
  (* login choices priority/category/opencode-go filter *)
  let go = integration "opencode-go" "OpenCode Go" [ key_method ] in
  let mcp =
    integration ~source:(Some "mcp") "srv" "Server" [ oauth_method ]
  in
  let choices = Auth_login.login_choices [ anthropic; go; mcp; openai ] in
  check "choices order"
    (List.map (fun choice -> choice.Auth_login.value) choices
    = [ "srv"; "openai"; "anthropic" ]);
  check "choice categories"
    (List.map (fun choice -> choice.Auth_login.category) choices
    = [ "MCP"; "Popular"; "Popular" ]);
  let go_connected =
    integration ~connections:[ cred "cred_1" "default" ] "opencode-go"
      "OpenCode Go" [ key_method ]
  in
  check "go with credential offered"
    (List.exists
       (fun choice -> choice.Auth_login.value = "opencode-go")
       (Auth_login.login_choices [ go_connected ]));
  (* form answers *)
  let fields =
    [
      Auth_login.form_field ~key:"region" ~required:true "string";
      Auth_login.form_field ~key:"count" "integer";
      Auth_login.form_field ~key:"mode" ~hidden:true
        ~default:(Json.String "auto") "string";
      Auth_login.form_field ~key:"extra"
        ~when_:[ ("region", "eq", Json.String "eu") ] "string";
    ]
  in
  (match
     Auth_login.answer_form (Some fields)
       [ "region=eu"; "count=3"; "extra=yes" ]
   with
   | Ok (Some answer) ->
       check "answer region"
         (List.assoc_opt "region" answer = Some (Json.String "eu"));
       check "answer count"
         (List.assoc_opt "count" answer = Some (Json.Number "3"));
       check "hidden default"
         (List.assoc_opt "mode" answer = Some (Json.String "auto"))
   | _ -> failwith "answer form");
  expect_error "answer syntax" "Expected --answer key=value"
    (Auth_login.answer_form (Some fields) [ "region" ]);
  expect_error "unknown field" "Unknown form field: nope"
    (Auth_login.answer_form (Some fields) [ "nope=1" ]);
  expect_error "inactive field" "Form field is not active: extra"
    (Auth_login.answer_form (Some fields) [ "region=us"; "count=1"; "extra=yes" ]);
  expect_error "json answer" "Expected a JSON value for form field: count"
    (Auth_login.answer_form (Some fields) [ "region=eu"; "count=abc" ]);
  expect_error "required" "region: Answer required"
    (Auth_login.answer_form
       ~prompt_field:(fun _ -> Ok None)
       (Some fields) []);
  let external_fields =
    [
      Auth_login.form_field ~key:"step" ~url:"https://example.com" "external";
    ]
  in
  expect_error "external supplied"
    "External form field requires interactive confirmation: step"
    (Auth_login.answer_form (Some external_fields) [ "step=true" ]);
  (* key login flow + events *)
  events := [];
  let saved = ref None in
  let client =
    {
      (base_client [ openai; anthropic ]) with
      Auth_login.connect_key =
        (fun ~integration_id ~key ~answer ->
          saved := Some (integration_id, key, answer);
          Ok ());
    }
  in
  (match
     Auth_login.login client
       (input ~target:"anthropic" ~method_target:"key" ())
   with
   | Ok () -> ()
   | Error message -> failwith ("key login: " ^ message));
  check "key saved"
    (match !saved with
     | Some ("anthropic", "sk-test", None) -> true
     | _ -> false);
  check "key events"
    (List.rev !events
    = [
        Auth_login.Intro "Connect an integration";
        Auth_login.Spinner_start "Saving credential...";
        Auth_login.Spinner_stop ("Connected to Anthropic", 0);
        Auth_login.Outro "Done";
      ]);
  (* non-interactive guards *)
  expect_error "no target noninteractive"
    "Pass an integration ID or name when running without an interactive \
     terminal"
    (Auth_login.login client (input ~interactive:false ()));
  expect_error "method noninteractive"
    "Pass --method when running without an interactive terminal"
    (Auth_login.login client
       (input ~target:"openai" ~interactive:false ()));
  expect_error "secret noninteractive"
    "API key input requires an interactive terminal"
    (Auth_login.login client
       (input ~target:"anthropic" ~interactive:false ()));
  let no_methods = integration "envonly" "EnvOnly"
      [ Auth_login.Env_method { names = [ "E" ] } ] in
  expect_error "no methods" "EnvOnly has no interactive login methods"
    (Auth_login.login (base_client [ no_methods ]) (input ~target:"envonly" ()));
  (* oauth auto flow with polling + cancel finalizer *)
  events := [];
  let cancelled = ref false in
  let polls = ref 0 in
  let attempt =
    {
      Auth_login.attempt_id = "con_1";
      url = "https://example.com/auth";
      instructions = "Open the URL";
      mode = "auto";
      paste = false;
      notice = Some "Terms apply";
      created_ms = 0;
      expires_ms = 1000;
    }
  in
  let client =
    {
      (base_client [ openai ]) with
      Auth_login.oauth_connect =
        (fun ~integration_id:_ ~method_id:_ ~answer:_ ~label:_ -> Ok attempt);
      oauth_status =
        (fun ~integration_id:_ ~attempt_id:_ ->
          incr polls;
          if !polls < 3 then Ok Auth_login.Pending
          else Ok Auth_login.Complete);
      oauth_cancel = (fun ~integration_id:_ ~attempt_id:_ -> cancelled := true);
    }
  in
  (match
     Auth_login.login client (input ~target:"openai" ~method_target:"oauth" ())
   with
   | Ok () -> ()
   | Error message -> failwith ("oauth login: " ^ message));
  check "oauth polled" (!polls = 3);
  check "oauth cancelled finalizer" !cancelled;
  check "oauth events"
    (List.mem (Auth_login.Log_info "Terms apply") !events
    && List.mem (Auth_login.Log_step "Waiting for authorization...") !events
    && List.mem (Auth_login.Log_success "Connected to OpenAI") !events
    && List.mem (Auth_login.Open_url "https://example.com/auth") !events);
  (* oauth code mode *)
  let completed_code = ref None in
  let client =
    {
      client with
      Auth_login.oauth_connect =
        (fun ~integration_id:_ ~method_id:_ ~answer:_ ~label:_ ->
          Ok { attempt with mode = "code" });
      oauth_complete =
        (fun ~integration_id:_ ~attempt_id:_ ~code ->
          completed_code := Some code;
          Ok ());
    }
  in
  (match
     Auth_login.login client (input ~target:"openai" ~method_target:"oauth" ())
   with
   | Ok () -> ()
   | Error message -> failwith ("oauth code: " ^ message));
  check "code completed" (!completed_code = Some "code-1");
  expect_error "code noninteractive"
    "This login requires an interactive terminal to enter the \
     authorization code"
    (Auth_login.login client
       (input ~target:"openai" ~method_target:"oauth" ~interactive:false ()));
  (* oauth failed/expired wording *)
  let client =
    {
      client with
      Auth_login.oauth_connect =
        (fun ~integration_id:_ ~method_id:_ ~answer:_ ~label:_ -> Ok attempt);
      oauth_status =
        (fun ~integration_id:_ ~attempt_id:_ ->
          Ok (Auth_login.Failed "denied by provider"));
    }
  in
  expect_error "oauth failed" "denied by provider"
    (Auth_login.login client (input ~target:"openai" ~method_target:"oauth" ()));
  let client =
    {
      client with
      Auth_login.oauth_status =
        (fun ~integration_id:_ ~attempt_id:_ -> Ok Auth_login.Expired);
    }
  in
  expect_error "oauth expired" "Authorization expired"
    (Auth_login.login client (input ~target:"openai" ~method_target:"oauth" ()));
  (* command flow *)
  let client =
    {
      (base_client
         [
           integration "cmd" "Cmd"
             [
               Auth_login.Command_method
                 { id = "cli"; label = "CLI"; command = [ "tool"; "login" ] };
             ];
         ])
      with
      Auth_login.command_connect =
        (fun ~integration_id:_ ~method_id:_ ->
          Ok
            {
              Auth_login.command_attempt_id = "con_2";
              command_created_ms = 0;
              command_expires_ms = 1000;
            });
      command_status =
        (fun ~integration_id:_ ~attempt_id:_ ->
          Ok (Auth_login.Command_pending (Some "working...\npartial")));
    }
  in
  (* first pending then complete via counter *)
  let calls = ref 0 in
  let client =
    {
      client with
      Auth_login.command_status =
        (fun ~integration_id:_ ~attempt_id:_ ->
          incr calls;
          if !calls = 1 then
            Ok (Auth_login.Command_pending (Some "working...\npartial"))
          else Ok Auth_login.Command_complete);
    }
  in
  events := [];
  (match Auth_login.login client (input ~target:"cmd" ()) with
   | Ok () -> ()
   | Error message -> failwith ("command login: " ^ message));
  check "command stderr line"
    (List.mem (Auth_login.Log_message "working...") !events);
  (* logout / switch *)
  let account =
    integration
      ~connections:[ cred "cred_1" "work"; cred "cred_2" "personal" ]
      "openai" "OpenAI" [ key_method ]
  in
  let removed = ref None in
  let client = base_client [ account ] in
  (match
     Auth_login.logout
       ~remove:(fun id ->
         removed := Some id;
         Ok ())
       client
       {
         Auth_login.account_target = Some "openai";
         credential_target = Some "WORK";
         account_interactive = true;
       }
   with
   | Ok () -> ()
   | Error message -> failwith ("logout: " ^ message));
  check "logout by label" (!removed = Some "cred_1");
  expect_error "credential not found"
    "Credential not found for OpenAI: nope"
    (Auth_login.choose_credential account "log out" (Some "nope"));
  let env_account =
    integration
      ~connections:[ Auth_models.Env_connection { name = "OPENAI_API_KEY"; status = None } ]
      "openai" "OpenAI" [ key_method ]
  in
  expect_error "env logout"
    "OpenAI is authenticated through OPENAI_API_KEY; unset the \
     environment variable to disconnect"
    (Auth_login.choose_credential env_account "log out" None);
  expect_error "no stored" "No stored credentials for OpenAI"
    (Auth_login.choose_credential env_account "switch to" None);
  (* export / import roundtrip *)
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~id:"cred_a" ~integration_id:"openai"
      (Credential.Key { key = "sk-a"; metadata = None })
  in
  ignore entry;
  (match
     Auth_login.export_output ~tty:true ~integrations:[ openai ]
       ~target:None (Credential.all store)
   with
   | Ok (Some warning, text) ->
       check "export warning" (warning = Auth_login.export_warning);
       let store2 = Credential.create_store () in
       (match Auth_login.import_text store2 text with
        | Ok summary ->
            check "import summary" (summary = "Imported 1 credential");
            check "imported active"
              (match Credential.active_entry store2 "openai" with
               | Some imported -> imported.id = "cred_a" && imported.active
               | None -> false);
            (match Auth_login.import_text store2 text with
             | Ok summary ->
                 check "reimport skipped"
                   (summary
                   = "Imported 0 credentials, skipped 1 already present")
             | Error message -> failwith message)
        | Error message -> failwith message)
   | _ -> failwith "export");
  print_endline "test_auth_login ok"
