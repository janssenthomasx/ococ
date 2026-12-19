open Ocaml_opencode_lib

(* CLI wiring summary: formatter fed to the runner, identity fed to
   provider/MCP/connect, goal real ops, server seed with MCP
   prompts + plugin commands, plugin transform snapshot merge,
   worktree start command from the project row, v1 migration
   startup/status. No network. *)

let check name condition =
  if not condition then failwith ("cli_wire: " ^ name)

let temp_dir label =
  let dir = Filename.temp_file label "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let _write path content =
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

let read path =
  let channel = open_in_bin path in
  let text = really_input_string channel (in_channel_length channel) in
  close_in channel;
  text

let parse text =
  match Config.parse_text text with
  | Ok (config, _) -> config
  | Error error -> failwith error.Json.message

let text_turn text =
  [
    Turn.Text_start { id = "t1"; native = None };
    Turn.Text_delta { id = "t1"; text; native = None };
    Turn.Text_end { id = "t1"; text = Some text; native = None };
    Turn.Finish
      {
        finish = { reason = Turn.Stop; detail = None; raw = None };
        usage = None;
        native = None;
      };
  ]

let () =
  (* --- formatter fed to the session runner: write tool formats --- *)
  let dir = temp_dir "cli_wire_fmt" in
  let config =
    parse
      {|{"formatter":{"markdown":{"command":["/bin/sh","-c","printf %s FMT >> \"$1\"","sh","$FILE"],"extensions":[".md"]}}}|}
  in
  let formatter = Cli_wire.formatter_of_config ~directory:dir config in
  let store = Session_store.create_store () in
  let agents = Agent.registry_of (Agent.builtins ~home:dir ()) in
  let calls = ref 0 in
  let provider _request =
    incr calls;
    if !calls = 1 then
      Ok
        [
          Turn.Tool_call
            {
              id = "call1";
              name = "write";
              namespace = None;
              input =
                Message.Object
                  [
                    ("path", Message.String "note.md");
                    ("content", Message.String "hello");
                  ];
              providerExecuted = None;
              native = None;
            };
          Turn.Finish
            {
              finish =
                { reason = Turn.Tool_calls; detail = None; raw = None };
              usage = None;
              native = None;
            };
        ]
    else Ok (text_turn "done")
  in
  let runner =
    Cli_wire.session_runner ~store ~agents ~cwd:dir ~provider
      ~sleep_ms:(fun _ -> ())
      ~ask:(fun _ -> (Permission.Once, None))
      ~formatter ()
  in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "session"
  in
  ignore
    (Session_runner.admit runner ~session_id:(Session.id session) "write it");
  (match Session_runner.drain runner ~session_id:(Session.id session) () with
   | Ok Session_runner.Succeeded -> ()
   | _ -> check "runner drain" false);
  check "formatter ran after write"
    (read (Filename.concat dir "note.md") = "helloFMT");

  (* --- identity: provider headers, connect registration, MCP --- *)
  let entries =
    [
      Config_load.Document
        {
          path = None;
          info =
            parse
              {|{"identities":{"cmd":{"type":"command","name":"Cmd","command":["/bin/echo","tok-123"]},"acme":{"type":"oidc","name":"Acme SSO","issuer":"https://idp.example.com","client_id":"c1"}},"providers":{"gw":{"name":"Gateway","identity":"cmd"},"plain":{"name":"Plain","identity":"acme"}}}|};
        };
    ]
  in
  let credentials = Credential.create_store () in
  let env : Oauth_exec.env =
    {
      transport = (fun _ -> Error "no network");
      user_agent = "test";
      now_ms = (fun () -> 1_700_000_000_000);
      sleep_ms = (fun _ -> ());
      getenv = Sys.getenv_opt;
      save = (fun ~integration_id:_ ~label:_ _ -> Ok ());
      storage_get = (fun _ -> None);
      storage_set = (fun _ _ -> ());
      active_credential = (fun _ -> None);
      command_of = (fun ~integration_id:_ ~method_id:_ -> None);
      litellm_base_url = None;
    }
  in
  let saved = ref [] in
  let service =
    Cli_wire.identity_service ~env ~entries ~credentials
      ~save:(fun ~integration_id value ->
        saved := (integration_id, value) :: !saved)
  in
  (* provider resolve: identity token in headers, no configured key *)
  let snapshot : Models_catalog.snapshot =
    {
      provider =
        {
          (Models_catalog.empty_provider "gw") with
          package = "@opencode/ai/providers/openai-compatible";
          settings =
            Some
              (Json.Object
                 [ ("baseURL", Json.String "http://127.0.0.1:9/v1") ]);
          headers = Some [ ("x-provider", "gw") ];
          identity = Some "cmd";
        };
      models = [ Models_catalog.empty_model "gw" "fast" ];
      environment = [];
    }
  in
  let runner_config =
    Runner_provider.create ~catalog:[ snapshot ] ~credentials
      ~getenv:(fun _ -> None) ~identity_service:service ()
  in
  let request : Session_runner.request =
    {
      session_id = "ses_test";
      agent = Agent.default_info "build";
      model = { Message.id = "fast"; providerID = "gw"; variant = None };
      step = 1;
      attempt = 1;
      last_step = false;
      system = [];
      history = [];
    }
  in
  (match Runner_provider.resolve runner_config request with
   | Ok resolved ->
       check "identity auth source"
         (resolved.auth_source = Runner_provider.Identity_token "cmd");
       check "identity bearer header"
         (List.assoc_opt "Authorization" resolved.headers
          = Some "Bearer tok-123");
       check "identity placeholder filled"
         (match service.headers (Some [ ("x-token", "{identity:cmd}") ]) with
          | Ok (Some filled) ->
              List.assoc_opt "x-token" filled = Some "tok-123"
          | _ -> false)
   | Error error ->
       check ("identity resolve: " ^ error.error.message) false);
  (* connect registration: oidc provider offers only sign-in *)
  let integrations =
    Cli_wire.auth_integrations ~entries ~credentials
      [
        {
          Auth_login.id = "plain";
          name = "plain";
          metadata_source = None;
          experimental_status = None;
          methods = [ Auth_login.Key_method { label = None; form = None } ];
          connections = [];
        };
        {
          Auth_login.id = "gw";
          name = "gw";
          metadata_source = None;
          experimental_status = None;
          methods = [ Auth_login.Key_method { label = None; form = None } ];
          connections = [];
        };
      ]
  in
  let plain = List.find (fun item -> item.Auth_login.id = "plain") integrations in
  check "connect name from config" (plain.name = "Plain");
  check "connect sign-in only"
    (match plain.methods with
     | [ Auth_login.OAuth_method { id = "identity:acme"; label; _ } ] ->
         label = "Sign in with Acme SSO"
     | _ -> false);
  let gw = List.find (fun item -> item.Auth_login.id = "gw") integrations in
  check "command identity no methods" (gw.methods = []);
  (* MCP identity provider + registration *)
  let provider =
    Cli_wire.mcp_identity_provider service ~server:"docs" ~identity:"cmd"
  in
  check "mcp identity token" (provider.token () = Some "tok-123");
  let mcp_config =
    parse
      {|{"mcp":{"servers":{"docs":{"type":"remote","url":"https://mcp.example.com","identity":"acme"},"local":{"type":"remote","url":"https://x.example.com","identity":"cmd"}}}}|}
  in
  let registry =
    Mcp_wiring.of_config ~directory:dir ~credentials
      ~identity_service:service
      ~identities:
        (Identity_wire.configured (Cli_wire.entries_configs entries))
      mcp_config
  in
  let docs = Option.get (Mcp_wiring.find registry "docs") in
  check "mcp oidc registration" (docs.integration_id <> None);
  check "mcp credentials under identity"
    (Mcp_wiring.credentials_integration docs = Some "identity:acme");
  let local = Option.get (Mcp_wiring.find registry "local") in
  check "mcp command identity no registration" (local.integration_id = None);

  (* --- goal real ops over kv storage --- *)
  let db_path = Filename.concat dir "goal.db" in
  let db =
    match Sqlite_store.open_store db_path with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  let goal_store = Session_store.create_store () in
  let goal_session =
    match Session_store.create goal_store () with
    | Ok session -> session
    | Error _ -> failwith "goal session"
  in
  let changed = ref [] in
  let goal =
    Cli_wire.goal_create ~store:goal_store ~db:(Some db)
      ~generate:(fun ~session_id:_ ~prompt:_ ->
        Ok {|{"verdict":"done","reason":"finished"}|})
      ~emit_changed:(fun ~session_id goal ->
        changed := (session_id, goal) :: !changed)
      ~persist:(fun _ -> ())
      ~compact:(fun ~session_id:_ -> ()) ()
  in
  (match
     Goal_wire.execute goal ~session_id:(Session.id goal_session)
       {
         Goal_wire.text = "ship it";
         files = [];
         agents = [];
         skills = [];
         delivery = Session_runner.Steer;
       }
   with
   | Ok () -> ()
   | Error message -> check ("goal execute: " ^ message) false);
  check "goal stored" (Goal_wire.read goal (Session.id goal_session) <> None);
  check "goal changed emitted" (!changed <> []);
  check "goal kickoff synthetic"
    (List.exists
       (function Message.Synthetic _ -> true | _ -> false)
       (Session.history goal_session));
  (* kv namespace shape: plugin:<hex opencode.goal>:session:<id> *)
  (match
     Sqlite_store.query_one db [ "key" ] "FROM kv ORDER BY key LIMIT 1"
   with
   | Ok (Some [ Some key ]) ->
       check "goal kv namespace"
         (String.length key > 7 && String.sub key 0 7 = "plugin:")
   | _ -> check "goal kv row" false);
  Goal_wire.idle goal ~session_id:(Session.id goal_session) ~background:[];
  (match Goal_wire.read goal (Session.id goal_session) with
   | Some state -> check "goal judge done" (state.status = Goal.Complete)
   | None -> check "goal after idle" false);
  Sqlite_store.close db;

  (* --- plugin transform snapshot merge --- *)
  let agents0 = Agent.registry_of (Agent.builtins ~home:dir ()) in
  let catalog0 = [ snapshot ] in
  let transforms =
    Json.Object
      [
        ( "agent",
          Json.Object
            [
              ( "agents",
                Json.Array
                  [
                    Json.Object
                      [
                        ("id", Json.String "build");
                        ("description", Json.String "from plugin");
                      ];
                    Json.Object
                      [
                        ("id", Json.String "mine");
                        ("mode", Json.String "primary");
                      ];
                  ] );
              ("default", Json.String "mine");
            ] );
        ( "command",
          Json.Array
            [
              Json.Object
                [
                  ("name", Json.String "hello");
                  ("description", Json.String "Say hello");
                ];
            ] );
        ( "provider",
          Json.Array
            [
              Json.Object
                [
                  ( "provider",
                    Json.Object
                      [
                        ("id", Json.String "gw");
                        ("name", Json.String "Gateway Two");
                        ( "package",
                          Json.String
                            "@opencode/ai/providers/openai-compatible" );
                      ] );
                  ( "models",
                    Json.Array
                      [
                        Json.Object
                          [
                            ("id", Json.String "fast");
                            ("providerID", Json.String "gw");
                            ("name", Json.String "Fast Two");
                          ];
                      ] );
                ];
            ] );
        ( "model",
          Json.Object
            [
              ("models", Json.Object []);
              ( "defaultModel",
                Json.Object
                  [
                    ("providerID", Json.String "gw");
                    ("modelID", Json.String "fast");
                  ] );
            ] );
      ]
  in
  let agents1, catalog1, commands1, default_model =
    Cli_wire.merge_transforms ~agents:agents0 ~catalog:catalog0
      ~commands:[ ("init", None) ] transforms
  in
  check "plugin agent merged"
    (match Agent.get agents1 "build" with
     | Some agent -> agent.description = Some "from plugin"
     | None -> false);
  check "plugin agent added" (Agent.get agents1 "mine" <> None);
  check "plugin agent default" (agents1.default = Some "mine");
  check "plugin provider merged"
    ((List.hd catalog1).provider.name = "Gateway Two");
  check "plugin model merged"
    ((List.hd (List.hd catalog1).models).name = "Fast Two");
  check "plugin command merged"
    (List.assoc_opt "hello" commands1 = Some (Some "Say hello"));
  check "plugin default model"
    (default_model
     = Some { Model_ref.provider_id = "gw"; model_id = "fast"; variant = None });

  (* --- server seed with MCP prompts + plugin commands --- *)
  let state = Server_gap.make_state () in
  let prompt : Mcp.prompt =
    {
      server = "docs";
      name = "summarize";
      title = None;
      description = Some "Summarize";
      arguments = [];
      raw = Json.Object [];
    }
  in
  Server_seed.seed_with_mcp_prompts ~plugin_commands:commands1 state
    {
      Server_seed.config = Config.empty;
      entries = [];
      directory = dir;
      home = dir;
      repos = dir;
      project_id = "proj";
      channel = "latest";
      skills = [];
      mcp_statuses = [];
      plugin_infos = [];
      integrations = [];
      permission_saved = [];
      permission_requests = [];
      forms = [];
      shells = [];
      ptys = [];
    }
    [ prompt ];
  let command_names =
    !(Server_gap.collection state "command")
    |> List.filter_map (fun command ->
           match Json.find "name" command with
           | Some (Json.String name) -> Some name
           | _ -> None)
  in
  check "seed mcp prompt command" (List.mem "docs:summarize" command_names);
  check "seed plugin command" (List.mem "hello" command_names);
  check "seed goal command via plugin list or builtin"
    (List.mem "init" command_names);

  (* --- worktree start command from project row --- *)
  let wt_db_path = Filename.concat dir "wt.db" in
  let wt_db =
    match Sqlite_store.open_store wt_db_path with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  ignore
    (Sqlite_store.exec wt_db
       (Printf.sprintf
          "INSERT INTO project (id, worktree, time_created, time_updated, sandboxes, commands) VALUES (%s, %s, 1, 1, '[]', %s);"
          (Sqlite_store.sql_text "proj1")
          (Sqlite_store.sql_text dir)
          (Sqlite_store.sql_text {|{"start":"make setup"}|})));
  let project =
    Cli_wire.worktree_project ~db:(Some wt_db) ~id:"proj1" ~worktree:dir
  in
  check "worktree start command" (project.start_command = Some "make setup");
  Sqlite_store.close wt_db;

  (* --- v1 migration startup/status --- *)
  let v1_path = Filename.concat dir "v1.db" in
  check "v1 status missing db completed"
    (Cli_wire.v1_status_json ~db_path:v1_path
     = Json.Object [ ("status", Json.String "completed") ]);
  (match Cli_wire.run_v1_migration ~db_path:v1_path ~data_dir:dir with
   | Ok V1_migration.Completed -> ()
   | _ -> check "v1 run fresh completed" false);
  check "v1 status after run"
    (Cli_wire.v1_status_json ~db_path:v1_path
     = Json.Object [ ("status", Json.String "completed") ]);

  print_endline "test_cli_wire ok"
