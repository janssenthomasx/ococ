open Ocaml_opencode_lib

(* Serve attach + registry seed + goal compact admission:
   - Cli_wire.attach_serve_db attaches space/machine/session_deep
     to the shared database before serving (rows survive restart);
   - goal ctx.session.compact admits the same one-pending
     compaction inbox item as the session.compact handler over the
     shared deep state (no synthetic message);
   - Cli_wire.load_plugins feeds the seeded registries as
     registry_seed, so transforms merge over real state and later
     plugins load over the merged registry. No network. *)

let check name condition =
  if not condition then failwith ("attach: " ^ name)

let temp_dir label =
  let dir = Filename.temp_file label "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let channel = open_out_bin path in
  output_string channel content;
  close_out channel

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

let open_db path =
  match Sqlite_store.open_store path with
  | Ok db -> db
  | Error error -> failwith (Sqlite_store.error_to_string error)

let () =
  let dir = temp_dir "attach" in
  let db_path = Filename.concat dir "opencode.db" in
  let db = open_db db_path in
  let store = Session_store.create_store () in
  let session = Session.create ~title:"hello" "ses_1" in
  ignore (Session_store.put store session);
  let first = Session.add_message session (Message.user "first") in
  let second = Session.add_message session (Message.user "second") in
  let deep = Session_deep.make_state () in
  Cli_wire.attach_serve_db ~deep ~db:(Some db) ~directory:dir
    ~project_id:"proj_1";
  check "deep attached" (Session_deep.db_of deep = Some db);
  check "gap directory configured"
    (Server_gap.default_state.directory = dir);
  check "gap project configured"
    (Server_gap.default_state.project_id = "proj_1");
  (* session rows exist as the wired store persists them, so the
     inbox foreign key holds *)
  ignore
    (Sqlite_store.exec db
       ("INSERT INTO project (id, worktree, time_created, time_updated, \
         sandboxes) VALUES ('proj_1', " ^ Sqlite_store.sql_text dir
       ^ ", 1, 1, '[]');"));
  let location : Sqlite_store.session_location =
    {
      project_id = "proj_1";
      directory = dir;
      slug = "attach";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  (match Sqlite_store.put_session db ~location session with
   | Ok _ -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));

  (* space write through the attached default state persists *)
  ignore
    (Server_media.space_write Server_media.default_state.space
       [ { Server_media.space = "alpha"; key = "a"; value = Some "1" } ]);
  (match
     Sqlite_store.query_one db [ "value" ]
       "FROM space WHERE space = 'alpha' AND key = 'a'"
   with
   | Ok (Some [ Some "1" ]) -> ()
   | _ -> check "space row persisted" false);

  (* machine registry attaches lazily over the same db *)
  let registry = Server_gap.registry_of Server_gap.default_state in
  (match
     Machine_link.invite registry ~name:"box" ~reach:[] ~replace:false
   with
   | Ok _ -> ()
   | Error _ -> check "machine invite" false);
  (match
     Sqlite_store.query_one db [ "id" ] "FROM machine WHERE id = 'box'"
   with
   | Ok (Some [ Some "box" ]) -> ()
   | _ -> check "machine row persisted" false);

  (* goal compact admission: one pending item, shared with handler *)
  let admitted =
    Cli_wire.compact_admission ~deep ~store ~session_id:"ses_1"
  in
  let item =
    match admitted with
    | Some item -> item
    | None -> failwith "attach: goal compact not admitted"
  in
  check "compaction kind" (item.kind = "compaction");
  check "compaction delivery steer" (item.delivery = "steer");
  check "no synthetic message added" (Session.count session = 2);
  let again =
    Cli_wire.compact_admission ~deep ~store ~session_id:"ses_1"
  in
  check "second admission returns pending"
    (match again with Some other -> other.id = item.id | None -> false);
  check "one pending only"
    (List.length (Session_deep.inbox_list deep "ses_1") = 1);
  (* handler over the same deep state returns the same pending item *)
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" ~deep store
  in
  let request =
    match
      Http_server.parse_request
        "POST /api/session/ses_1/compact HTTP/1.1\r\nhost: localhost\r\ncontent-length: \
         2\r\n\r\n{}"
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let response =
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  check "handler compact 200" (response.status = 200);
  check "handler returns goal pending item"
    (match Json.parse response.body with
     | Ok json -> (
         match Json.find "data" json with
         | Some data -> Json.find "id" data = Some (Json.String item.id)
         | None -> false)
     | Error _ -> false);
  (* idempotent same id, conflict on message id / other kind *)
  (match
     Session_deep.admit_compaction deep store ~session_id:"ses_1"
       ~id:item.id ()
   with
   | Session_deep.Compaction_admitted same ->
       check "same id idempotent" (same.id = item.id)
   | _ -> check "same id idempotent" false);
  (match
     Session_deep.admit_compaction deep store ~session_id:"ses_1"
       ~id:(Message.id first) ()
   with
   | Session_deep.Compaction_conflict id ->
       check "message id conflicts" (id = Message.id first)
   | _ -> check "message id conflicts" false);
  ignore
    (Session_deep.admit deep ~session_id:"ses_1" ~id:"msg_user1"
       ~kind:"user" ~payload:(Json.Object []) ~delivery:"queue"
       ~admitted_after:2);
  (match
     Session_deep.admit_compaction deep store ~session_id:"ses_1"
       ~id:"msg_user1" ()
   with
   | Session_deep.Compaction_conflict _ -> ()
   | _ -> check "other kind id conflicts" false);
  (match
     Session_deep.admit_compaction deep store ~session_id:"ses_nope" ()
   with
   | Session_deep.Compaction_session_not_found -> ()
   | _ -> check "unknown session" false);
  check "goal compact unknown session admits nothing"
    (Cli_wire.compact_admission ~deep ~store ~session_id:"ses_nope"
     = None);
  ignore second;

  (* staged revert commits before admission *)
  let session2 = Session.create ~title:"two" "ses_2" in
  ignore (Session_store.put store session2);
  (match Sqlite_store.put_session db ~location session2 with
   | Ok _ -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));
  ignore (Session.add_message session2 (Message.user "keep"));
  let dropped = Session.add_message session2 (Message.user "drop") in
  (match
     Session_deep.stage_revert deep store ~session_id:"ses_2"
       ~message_id:(Message.id dropped) ()
   with
   | Ok _ -> ()
   | Error _ -> check "stage revert" false);
  check "revert staged" (Session_deep.revert_of deep "ses_2" <> None);
  ignore (Cli_wire.compact_admission ~deep ~store ~session_id:"ses_2");
  check "revert committed by admission"
    (Session_deep.revert_of deep "ses_2" = None
    && Session.count session2 = 1);

  (match
     Sqlite_store.query_one db [ "type" ]
       ("FROM session_inbox WHERE id = " ^ Sqlite_store.sql_text item.id)
   with
   | Ok (Some [ Some "compaction" ]) -> ()
   | _ -> check "compaction inbox row persisted" false);
  (* restart: fresh deep + gap state over the same file reloads
     the pending compaction, space row and machine invitation *)
  Sqlite_store.close db;
  let db = open_db db_path in
  let deep2 = Session_deep.make_state () in
  Cli_wire.attach_serve_db ~deep:deep2 ~db:(Some db) ~directory:dir
    ~project_id:"proj_1";
  check "pending compaction reloaded"
    (Session_deep.inbox_list deep2 "ses_1"
     |> List.exists (fun (entry : Session_deep.inbox_item) ->
            entry.id = item.id && entry.kind = "compaction"));
  check "space head reloaded"
    (Server_media.space_head Server_media.default_state.space "alpha" = 1);
  let registry2 = Server_gap.registry_of Server_gap.default_state in
  check "machine reloaded"
    (match Machine_link.list_json registry2 with
     | Json.Array entries ->
         List.exists
           (fun entry -> Json.find "id" entry = Some (Json.String "box"))
           entries
     | _ -> false);
  Sqlite_store.close db;

  (* --- registry_seed fed to plugin transforms --- *)
  let config_dir = Filename.concat dir "config" in
  Unix.mkdir config_dir 0o755;
  Unix.mkdir (Filename.concat config_dir "plugin") 0o755;
  let aaa_dir = Filename.concat config_dir "plugin/aaa" in
  Unix.mkdir aaa_dir 0o755;
  ignore
    (compile_plugin ~dir:aaa_dir ~name:"server"
       {|open Plugin_sdk

let snapshot = ref (Json.Object [])

let set_description description snapshot =
  let map_agent = function
    | Json.Object fields as agent ->
        if Json.find "id" agent = Some (Json.String "build") then
          Json.Object
            (("description", Json.String description)
            :: List.remove_assoc "description" fields)
        else agent
    | other -> other
  in
  match Json.find "agent" snapshot with
  | Some (Json.Object agent_fields) ->
      let agents =
        match Json.find "agents" (Json.Object agent_fields) with
        | Some (Json.Array items) -> Json.Array (List.map map_agent items)
        | _ -> Json.Array []
      in
      Json.Object
        [ ( "agent",
            Json.Object
              (("agents", agents) :: List.remove_assoc "agents" agent_fields)
          ) ]
  | _ -> snapshot

let () =
  serve_server
    { (default_server ~id:"test.aaa") with
      on_load =
        (fun params ->
          let state =
            match Json.find "state" params with
            | Some value -> value
            | None -> Json.Object []
          in
          snapshot := set_description "first" (snapshot_of_seed state);
          Ok ());
      transforms = (fun () -> !snapshot) }
|});
  let bbb_dir = Filename.concat config_dir "plugin/bbb" in
  Unix.mkdir bbb_dir 0o755;
  ignore
    (compile_plugin ~dir:bbb_dir ~name:"server"
       {|open Plugin_sdk

(* The transform depends on the seeded registry state the host
   passes to load: the first plugin's agent description. *)
let snapshot = ref (Json.Object [])

let () =
  serve_server
    { (default_server ~id:"test.bbb") with
      commands =
        [ { name = "hello"; description = Some "Say hello";
            run = (fun _ -> Ok ()) } ];
      on_load =
        (fun params ->
          let state =
            match Json.find "state" params with
            | Some value -> value
            | None -> Json.Object []
          in
          let seeded = snapshot_of_seed state in
          let agents =
            match Json.find "agent" seeded with
            | Some agent -> (
                match Json.find "agents" agent with
                | Some (Json.Array items) -> items
                | _ -> [])
            | None -> []
          in
          let agents =
            List.map
              (function
                | Json.Object fields as agent ->
                    if Json.find "id" agent = Some (Json.String "build") then
                      let description =
                        match Json.find "description" agent with
                        | Some (Json.String value) -> value
                        | _ -> "unseeded"
                      in
                      Json.Object
                        (("description",
                          Json.String (description ^ "+second"))
                        :: List.remove_assoc "description" fields)
                    else agent
                | other -> other)
              agents
          in
          let commands =
            match Json.find "command" seeded with
            | Some (Json.Array items) -> items
            | _ -> []
          in
          snapshot :=
            Json.Object
              [ ( "agent",
                  Json.Object [ ("agents", Json.Array agents) ] );
                ( "command",
                  Json.Array
                    (commands
                    @ [ Json.Object
                          [ ("name", Json.String "hello");
                            ("description", Json.String "Say hello") ] ]) )
              ];
          Ok ());
      transforms = (fun () -> !snapshot) }
|});
  let agents0 = Agent.registry_of (Agent.builtins ~home:dir ()) in
  let catalog0 =
    [
      {
        Models_catalog.provider = Models_catalog.empty_provider "gw";
        models = [ Models_catalog.empty_model "gw" "fast" ];
        environment = [];
      };
    ]
  in
  let agents, _catalog, commands, _default_model, wiring =
    Cli_wire.load_plugins ~install:None ~config_directories:[ config_dir ]
      ~config_directory:config_dir ~entries:[] ~agents:agents0
      ~catalog:catalog0 ~commands:[ ("init", Some "Initialize") ]
  in
  check "second plugin saw first transform"
    (match Agent.get agents "build" with
     | Some agent -> agent.description = Some "first+second"
     | None -> false);
  check "seeded command kept"
    (List.mem_assoc "init" commands && List.mem_assoc "hello" commands);
  (match wiring with
   | None -> check "wiring present" false
   | Some wiring ->
       let registry = wiring.Plugin_wiring.registry in
       let registry_agents = Plugin_transform.registry_agents registry in
       check "registry seeded with builtins"
         (List.mem_assoc "build" registry_agents.agents
         && List.mem_assoc "plan" registry_agents.agents);
       check "registry merged transform"
         (match List.assoc_opt "build" registry_agents.agents with
          | Some agent ->
              Json.find "description" agent
              = Some (Json.String "first+second")
          | None -> false);
       check "registry seeded commands"
         (List.mem_assoc "init"
            (Plugin_transform.registry_commands registry));
       check "registry seeded providers"
         (List.mem_assoc "gw"
            (Plugin_transform.registry_providers registry));
       Plugin_wiring.shutdown wiring);
  print_endline "test_attach ok"
