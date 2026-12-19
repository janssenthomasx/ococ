(* par107: env-secret set/remove through the cli/TUI path publish
   env_secret.updated (core/src/env-secret.ts set/remove:
   bus.publish(Event.Updated, {name, scope, projectID?},
   {global: true}); schema/src/env-secret.ts Updated ephemeral).
   Set publishes after a successful write, remove only when a
   row was actually deleted, validation failures publish
   nothing. Payload matches the server_gap HTTP path
   (experimental.secret.set/remove). *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("test_par107: " ^ name)

let ctx : Cli.context =
  let paths : Global_paths.t =
    {
      home = "/tmp";
      data = "/tmp";
      cache = "/tmp";
      config = "/tmp";
      state = "/tmp";
      tmp = "/tmp";
      bin = "/tmp";
      log = "/tmp";
      repos = "/tmp";
      db = "/tmp/par107.db";
    }
  in
  {
    Cli.config = Config.empty;
    config_entries = [];
    wired = None;
    store = Session_store.create_store ();
    credentials = Credential.create_store ();
    catalog = [];
    connected = false;
    connected_ids = [];
    refresh_connected = (fun () -> ());
    agents = { Agent.agents = []; default = None };
    formatter = Cli_wire.formatter_of_config ~directory:"/tmp" Config.empty;
    identity_service = ref None;
    goal = ref None;
    plugin_commands = [];
    plugin_default_model = None;
    plugin_wiring = None;
    deferred_plugin_load = ref None;
    deferred_catalog_load = ref None;
    catalog_mutex = Mutex.create ();
    deep = Session_deep.make_state ();
    compaction_executor = ref None;
    config_wire =
      Config_wire.create ~paths ~directory:"/tmp" ~project_id:"" ~entries:[];
  }

let drain () = Server_gap.drain_events Server_gap.default_state

let field name json =
  match Json.find name json with
  | Some (Json.String value) -> Some value
  | _ -> None

let () =
  Cli.env_secret_memory := [];
  ignore (drain ());
  (* project set publishes {name, scope:"project", projectID} *)
  (match
     Cli.env_secret_set ctx ~name:"PAR107_KEY"
       ~scope:Tool_hooks.Env_secret.Project ~value:"v1"
   with
   | Ok summary ->
       check "set summary name" (summary.name = "PAR107_KEY");
       check "set summary scope"
         (summary.scope = Tool_hooks.Env_secret.Project)
   | Error message -> failwith ("test_par107: set failed: " ^ message));
  (match drain () with
   | [ ("env_secret.updated", data) ] ->
       check "set event name" (field "name" data = Some "PAR107_KEY");
       check "set event scope" (field "scope" data = Some "project");
       check "set event projectID"
         (field "projectID" data
          = Some (Cli.env_secret_project_id ctx));
       check "set event carries no value" (Json.find "value" data = None)
   | events ->
       failwith
         (Printf.sprintf "test_par107: expected one set event, got %d"
            (List.length events)));
  (* global set publishes {name, scope:"global"} without projectID *)
  (match
     Cli.env_secret_set ctx ~name:"PAR107_GLOBAL"
       ~scope:Tool_hooks.Env_secret.Global ~value:"v2"
   with
   | Ok _ -> ()
   | Error message -> failwith ("test_par107: global set failed: " ^ message));
  (match drain () with
   | [ ("env_secret.updated", data) ] ->
       check "global event name" (field "name" data = Some "PAR107_GLOBAL");
       check "global event scope" (field "scope" data = Some "global");
       check "global event omits projectID"
         (Json.find "projectID" data = None)
   | events ->
       failwith
         (Printf.sprintf "test_par107: expected one global event, got %d"
            (List.length events)));
  (* validation failures publish nothing: reserved name, bad
     name, empty value *)
  List.iter
    (fun (name, value) ->
      match
        Cli.env_secret_set ctx ~name
          ~scope:Tool_hooks.Env_secret.Project ~value
      with
      | Ok _ -> failwith ("test_par107: invalid set accepted: " ^ name)
      | Error _ -> ())
    [ ("PATH", "v"); ("lower_case", "v"); ("PAR107_EMPTY", "") ];
  check "invalid sets publish nothing" (drain () = []);
  (* remove of an existing secret publishes the same payload *)
  (match
     Cli.env_secret_remove ctx ~name:"PAR107_KEY"
       ~scope:Tool_hooks.Env_secret.Project
   with
   | Ok () -> ()
   | Error message -> failwith ("test_par107: remove failed: " ^ message));
  (match drain () with
   | [ ("env_secret.updated", data) ] ->
       check "remove event name" (field "name" data = Some "PAR107_KEY");
       check "remove event scope" (field "scope" data = Some "project");
       check "remove event projectID"
         (field "projectID" data = Some (Cli.env_secret_project_id ctx))
   | events ->
       failwith
         (Printf.sprintf "test_par107: expected one remove event, got %d"
            (List.length events)));
  (* remove of a missing secret is a no-op without an event
     (env-secret.ts: if (!deleted) return) *)
  (match
     Cli.env_secret_remove ctx ~name:"PAR107_KEY"
       ~scope:Tool_hooks.Env_secret.Project
   with
   | Ok () -> ()
   | Error message ->
       failwith ("test_par107: second remove failed: " ^ message));
  check "missing remove publishes nothing" (drain () = []);
  (* scope mismatch does not delete or publish: the global secret
     is not removed by a project-scoped remove *)
  (match
     Cli.env_secret_remove ctx ~name:"PAR107_GLOBAL"
       ~scope:Tool_hooks.Env_secret.Project
   with
   | Ok () -> ()
   | Error message ->
       failwith ("test_par107: scoped remove failed: " ^ message));
  check "wrong-scope remove publishes nothing" (drain () = []);
  check "global secret survives wrong-scope remove"
    (List.exists
       (fun (row : Cli.env_secret_row) -> row.name = "PAR107_GLOBAL")
       !Cli.env_secret_memory);
  Cli.env_secret_memory := [];
  print_endline "test_par107 ok"
