(* CLI wiring summary: feeds the already-aligned subsystems their
   real inputs at the CLI surface, mirroring the original's
   location-service composition (server routes layer merge,
   model-resolver identity prepare, mcp register/identityProvider,
   goal plugin ctx, formatter service, plugin transform state,
   worktree project row, V1Migration.layer fork at server start).
   No new commands, flags, or wording are invented here. *)

(* ---------- config entries / flags ---------- *)

let entries_configs (entries : Config_load.entry list) : Config.t list =
  List.filter_map
    (function
      | Config_load.Document { info; _ } -> Some info
      | Config_load.Integration { info; _ } -> Some info
      | Config_load.Wellknown { info; _ } -> Some info
      | Config_load.Directory _ -> None)
    entries

(* experimental flag resolution (Server_seed.resolve_flags is the
   flag registry port); channel is the build channel. *)
let flag_enabled ?(channel = "latest") entries key =
  Server_seed.resolve_flags ~channel entries
  |> List.assoc_opt key
  |> Option.map (fun (state : Server_seed.flag_state) -> state.enabled)
  |> Option.value ~default:false

(* ---------- serve database attach (Database-backed services) ---------- *)

(* Server start attaches the shared database to the space store,
   machine registry/invitations (Server_gap.configure ~db, which
   attaches Server_media + Machine_link) and the session deep
   state (session_inbox + session_v2 location/fork/revert), as the
   original layers read their tables at startup. Idempotent for
   the deep state already attached to the same database handle in
   load_context. *)
let attach_serve_db ~deep ~db ~directory ~project_id =
  Server_gap.configure ~directory ~project_id ?db ();
  match db with
  | None -> ()
  | Some db -> (
      match Session_deep.db_of deep with
      | Some attached when attached == db -> ()
      | _ -> Session_deep.attach_db deep db)

(* Goal ctx.session.compact: the same compaction inbox admission
   as session.compact (staged revert commits first, one pending
   compaction per session), not a synthetic message. Returns the
   admitted/pending item; conflict and unknown session admit
   nothing. *)
let compact_admission ~deep ~store ~session_id =
  match Session_deep.admit_compaction deep store ~session_id () with
  | Session_deep.Compaction_admitted item -> Some item
  | Session_deep.Compaction_conflict _
  | Session_deep.Compaction_session_not_found ->
      None

(* ---------- identity service (core/src/identity.ts) ---------- *)

(* Latest saved credential value for an integration (credentials.list
   order, last wins), the shape Identity.create_service reads. *)
let latest_credential_value credentials integration_id =
  match Credential.list credentials integration_id with
  | [] -> None
  | rows -> Some (List.nth rows (List.length rows - 1)).Credential.value

(* Identity token service fed from config entries; [save] persists a
   renewed/invalidated credential under its integration id. *)
let identity_service ~env ~entries ~credentials ~save =
  Identity_wire.service env ~entries:(entries_configs entries)
    ~credentials:(latest_credential_value credentials)
    ~save

(* /connect registration: identity sign-ins onto the integration
   list (config/plugin/identity.ts + integration offered). *)
let connect_integrations ~entries ~credentials integrations =
  Identity_wire.register_connect ~entries:(entries_configs entries)
    ~required:(flag_enabled entries "identity_status")
    ~credentials:(latest_credential_value credentials)
    ~credential_entries:(Credential.list credentials)
    integrations

let auth_integrations ~entries ~credentials integrations =
  connect_integrations ~entries ~credentials
    (List.map Connect.of_auth_login integrations)
  |> List.map Connect.to_auth_login

(* MCP identity auth provider (mcp/oauth.ts identityProvider). *)
let mcp_identity_provider = Mcp_wiring.identity_provider

(* ---------- formatter feed (formatter.ts service) ---------- *)

let formatter_of_config ~directory config =
  Formatter.of_config ~directory config

(* Session runner with the location formatter fed in, so
   edit/write/patch format after writing (FileWrite.commit). *)
let session_runner ~store ~agents ~cwd ~provider ?title_provider ?sleep_ms
    ?on_event ?ask ?formatter ?tool_output ?tool_hooks () =
  Session_runner.create ~store ~agents ~cwd ~provider ?title_provider
    ?sleep_ms ?on_event ?ask ?formatter ?tool_output ?tool_hooks ()

let multistep_runner ~surface ~store ~agents ~cwd ~provider ?title_provider
    ?sleep_ms ?on_event ?compaction ?formatter ?tool_output ?tool_hooks
    ~permission_mode () =
  Runner_multistep.create ~surface ~store ~agents ~cwd ~provider
    ?title_provider ?sleep_ms ?on_event ?compaction ?formatter ?tool_output
    ?tool_hooks ~permission_mode ()

(* ---------- goal plugin real ops (plugin/goal.ts ctx) ---------- *)

(* Plugin storage namespace (plugin/host.ts storage): kv keys are
   plugin:<hex of plugin id, 4 digits per char>:<key>. *)
let plugin_storage_namespace plugin_id =
  let buffer = Buffer.create 64 in
  Buffer.add_string buffer "plugin:";
  String.iter
    (fun c -> Printf.bprintf buffer "%04x" (Char.code c))
    plugin_id;
  Buffer.add_char buffer ':';
  Buffer.contents buffer

let goal_plugin_id = "opencode.goal"

(* Goal storage over the kv table when a database is wired, an
   in-memory table otherwise (the original always has the kv
   service; the fallback keeps --standalone in-memory runs working
   for the process lifetime). *)
let goal_storage ~db () : Goal_wire.storage =
  let namespace = plugin_storage_namespace goal_plugin_id in
  match db with
  | None ->
      let table = Hashtbl.create 8 in
      {
        Goal_wire.get = (fun key -> Hashtbl.find_opt table key);
        set = (fun key value -> Hashtbl.replace table key value);
        remove = (fun key -> Hashtbl.remove table key);
        scan =
          (fun prefix ->
            Hashtbl.fold
              (fun key value acc ->
                if
                  String.length key >= String.length prefix
                  && String.sub key 0 (String.length prefix) = prefix
                then (key, value) :: acc
                else acc)
              table []
            |> List.sort (fun (a, _) (b, _) -> String.compare a b));
      }
  | Some db ->
      let ensure () =
        ignore
          (Sqlite_store.exec db
             "CREATE TABLE IF NOT EXISTS `kv` (`key` text PRIMARY KEY, \
              `value` text NOT NULL, `time_created` integer NOT NULL, \
              `time_updated` integer NOT NULL);")
      in
      ensure ();
      let now () = int_of_float (Unix.gettimeofday () *. 1000.) in
      {
        Goal_wire.get =
          (fun key ->
            match
              Sqlite_store.query_one db [ "value" ]
                ("FROM kv WHERE key = "
                ^ Sqlite_store.sql_text (namespace ^ key))
            with
            | Ok (Some [ Some text ]) -> (
                match Json.parse text with Ok value -> Some value | _ -> None)
            | _ -> None);
        set =
          (fun key value ->
            let at = now () in
            ignore
              (Sqlite_store.exec db
                 (Printf.sprintf
                    "INSERT INTO kv (key, value, time_created, \
                     time_updated) VALUES (%s, %s, %d, %d) ON CONFLICT(key) \
                     DO UPDATE SET value = excluded.value, time_updated = \
                     excluded.time_updated;"
                    (Sqlite_store.sql_text (namespace ^ key))
                    (Sqlite_store.sql_text (Json.to_string value))
                    at at)));
        remove =
          (fun key ->
            ignore
              (Sqlite_store.exec db
                 ("DELETE FROM kv WHERE key = "
                 ^ Sqlite_store.sql_text (namespace ^ key)
                 ^ ";")));
        scan =
          (fun prefix ->
            match
              Sqlite_store.query db [ "key"; "value" ]
                ("FROM kv WHERE key >= "
                ^ Sqlite_store.sql_text (namespace ^ prefix)
                ^ " AND key < "
                ^ Sqlite_store.sql_text (namespace ^ prefix ^ "\xff")
                ^ " ORDER BY key")
            with
            | Ok rows ->
                List.filter_map
                  (function
                    | [ Some key; Some text ] -> (
                        match Json.parse text with
                        | Ok value ->
                            Some
                              ( String.sub key (String.length namespace)
                                  (String.length key
                                  - String.length namespace),
                                value )
                        | Error _ -> None)
                    | _ -> None)
                  rows
            | Error _ -> []);
      }

(* Watchdog timers (FiberMap in the original): deadlines checked on
   SIGALRM; arming replaces any previous timer for the session. *)
type timers = {
  mutable entries : (string * float * (unit -> unit)) list;
}

let timers = { entries = [] }
let timers_installed = ref false

let fire_due_timers () =
  let now = Unix.gettimeofday () in
  let due, pending =
    List.partition (fun (_, deadline, _) -> deadline <= now) timers.entries
  in
  timers.entries <- pending;
  List.iter (fun (_, _, callback) -> try callback () with _ -> ()) due

let schedule_alarm () =
  match timers.entries with
  | [] -> ignore (Unix.alarm 0)
  | entries ->
      let earliest =
        List.fold_left
          (fun acc (_, deadline, _) -> min acc deadline)
          infinity entries
      in
      let delay = max 1 (int_of_float (ceil (earliest -. Unix.gettimeofday ()))) in
      ignore (Unix.alarm delay)

let install_timers () =
  if not !timers_installed then begin
    timers_installed := true;
    Sys.set_signal Sys.sigalrm
      (Sys.Signal_handle
         (fun _ ->
           fire_due_timers ();
           schedule_alarm ()))
  end

let arm_timer ~session_id ~delay_ms callback =
  install_timers ();
  timers.entries <-
    (session_id, Unix.gettimeofday () +. (float_of_int delay_ms /. 1000.), callback)
    :: List.filter (fun (id, _, _) -> id <> session_id) timers.entries;
  schedule_alarm ()

let disarm_timer ~session_id =
  timers.entries <-
    List.filter (fun (id, _, _) -> id <> session_id) timers.entries;
  if !timers_installed then schedule_alarm ()

let has_timer ~session_id =
  List.exists (fun (id, _, _) -> id = session_id) timers.entries

(* Process boot id (goal.ts boot(): one random UUID per process). *)
let boot_id =
  lazy
    (let random = Random.State.make_self_init () in
     let hex n =
       String.init n (fun _ -> "0123456789abcdef".[Random.State.int random 16])
     in
     Printf.sprintf "%s-%s-4%s-%s-%s" (hex 8) (hex 4) (hex 3)
       (let variant = hex 4 in
        String.make 1 "89ab".[Random.State.int random 4]
        ^ String.sub variant 1 3)
       (hex 12))

(* Real goal ops over the session store. [generate] is the judge
   model call, [emit_changed] publishes rpc changed, [persist]
   writes a session through after synthetic/prompt/title changes,
   [compact] admits compaction for the session. *)
let disarm_all_timers () =
  timers.entries <- [];
  if !timers_installed then schedule_alarm ()

let goal_ops ?deep ?wake ?on_enqueued ?on_title_changed ~store ~db ~generate
    ~emit_changed ~persist ~compact () : Goal_wire.ops =
  let append session_id message =
    match Session_store.get store session_id with
    | Some session ->
        ignore (Session.add_message session message);
        persist session
    | None -> ()
  in
  let delivery_string = function
    | Session_runner.Steer -> "steer"
    | Session_runner.Queue -> "queue"
  in
  let metadata_json metadata =
    Json.Object
      (List.map
         (fun (name, value) ->
           (name, Runner_provider.json_of_message_json value))
         metadata)
  in
  (* session/synthetic.ts + session prompt admission: goal
     synthetics/prompts go through the inbox (delivery honored,
     enqueued event, wake_on_restart for synthetics), never a
     direct history append. A staged revert suppresses the
     synthetic wake; a prompt commits the revert first. The
     [wake] callback supplied by cli only wakes a session whose
     drain another thread owns -- idle callers drive the turn
     themselves (TUI/mini/ACP transport, serve handler wake,
     goal idle recursion), so waking here too would double-drive. *)
  let admit ~session_id ~kind ~payload ~delivery =
    match deep with
    | None -> None
    | Some deep ->
        let session = Session_store.get store session_id in
        let id = Message.create_id () in
        let item =
          Session_deep.admit deep ~session_id ~id ~kind ~payload
            ~delivery:(delivery_string delivery)
            ~admitted_after:
              (match session with
               | Some session -> Session.count session
               | None -> 0)
        in
        (match on_enqueued with
         | Some publish ->
             publish ~session_id ~inbox_id:id
               ~item:(Session_deep.inbox_item_json item)
         | None -> ());
        Some (deep, session, id)
  in
  let staged_revert deep session_id session =
    Session_deep.revert_of deep session_id <> None
    ||
    match session with
    | Some session -> session.Session.revert <> None
    | None -> false
  in
  {
    Goal_wire.storage = goal_storage ~db ();
    emit_changed;
    synthetic =
      (fun ~session_id ~text ~description ~metadata ~delivery ->
        let payload =
          Json.Object
            ([ ("text", Json.String text) ]
            @ (match description with
               | Some description ->
                   [ ("description", Json.String description) ]
               | None -> [])
            @ [ ("metadata", metadata_json metadata) ])
        in
        match admit ~session_id ~kind:"synthetic" ~payload ~delivery with
        | Some (deep, session, id) ->
            if not (staged_revert deep session_id session) then begin
              Session_deep.set_wake_on_restart deep ~session_id ~id;
              match wake with
              | Some wake -> wake ~session_id ~inbox_id:id
              | None -> ()
            end
        | None ->
            append session_id
              (Message.synthetic ~metadata ?description text));
    prompt =
      (fun ~session_id ~input ~text ~metadata ->
        let payload =
          Json.Object
            ([ ("text", Json.String text);
               ("metadata", metadata_json metadata) ]
            @ (match input.Goal_wire.files with
               | [] -> []
               | files -> [ ("files", Json.Array files) ])
            @ (match input.agents with
               | [] -> []
               | agents -> [ ("agents", Json.Array agents) ])
            @ (match input.skills with
               | [] -> []
               | skills -> [ ("skills", Json.Array skills) ]))
        in
        (match deep with
         | Some deep ->
             ignore
               (Session_deep.commit_revert deep store ~session_id)
         | None -> ());
        match
          admit ~session_id ~kind:"user" ~payload
            ~delivery:input.delivery
        with
        | Some (_deep, _session, id) -> (
            match wake with
            | Some wake -> wake ~session_id ~inbox_id:id
            | None -> ())
        | None ->
            let convert items =
              match items with
              | [] -> None
              | items ->
                  Some
                    (List.map Runner_provider.message_json_of_json items)
            in
            append session_id
              (Message.user ~metadata
                 ?files:(convert input.Goal_wire.files)
                 ?agents:(convert input.agents)
                 ?skills:(convert input.skills) text));
    generate;
    compact;
    get_session = (fun session_id -> Session_store.get store session_id);
    update_title =
      (fun ~session_id ~title ->
        match Session_store.get store session_id with
        | Some session ->
            session.Session.title <- Some title;
            Session.touch session;
            persist session;
            (match on_title_changed with
             | Some notify -> notify ~session_id ~title
             | None -> ())
        | None -> ());
    history =
      (fun ~session_id ->
        match Session_store.get store session_id with
        | Some session -> List.rev (Session.history session)
        | None -> []);
    now_ms = (fun () -> Unix.gettimeofday () *. 1000.);
    new_id = (fun () -> Message.create_id ());
    boot = Lazy.force boot_id;
    arm_timer;
    disarm_timer;
    has_timer;
    log_warning = (fun message -> prerr_endline message);
  }

let goal_create ?deep ?wake ?on_enqueued ?on_title_changed ~store ~db
    ~generate ~emit_changed ~persist ~compact () =
  let goal =
    Goal_wire.create
      (goal_ops ?deep ?wake ?on_enqueued ?on_title_changed ~store ~db
         ~generate ~emit_changed ~persist ~compact ())
  in
  Goal_wire.sweep goal;
  goal

(* ---------- plugin transform snapshot merge ---------- *)

(* Seed state for Plugin_js.load: the real agent registry, catalog
   providers/models and command list, in the host state shape, so
   transform callbacks edit the live registries (core/state.ts
   replay over the seeded state). *)
let agent_seed_json (agent : Agent.info) =
  Json.Object
    ([
       ("id", Json.String agent.id);
       ("name", Json.String agent.name);
       ("mode", Json.String (Agent.mode_to_string agent.mode));
       ("hidden", Json.Bool agent.hidden);
     ]
    @ (match agent.description with
       | Some description -> [ ("description", Json.String description) ]
       | None -> [])
    @ (match agent.system with
       | Some system -> [ ("system", Json.String system) ]
       | None -> [])
    @
    match agent.model with
    | Some ref ->
        [
          ( "model",
            Json.Object
              ([
                 ("id", Json.String ref.Model_ref.model_id);
                 ("providerID", Json.String ref.provider_id);
               ]
              @
              match ref.variant with
              | Some variant -> [ ("variant", Json.String variant) ]
              | None -> []) );
        ]
    | None -> [])

let plugin_seed_state ~agents ~catalog ~commands =
  let agent_map =
    Json.Object
      (List.map
         (fun (agent : Agent.info) -> (agent.id, agent_seed_json agent))
         agents.Agent.agents)
  in
  let provider_map =
    Json.Object
      (List.map
         (fun (snapshot : Models_catalog.snapshot) ->
           ( snapshot.provider.id,
             Json.Object
               [
                 ("provider", Models_catalog.provider_to_json snapshot.provider);
                 ( "models",
                   Json.Object
                     (List.map
                        (fun (model : Models_catalog.model_info) ->
                          (model.id, Models_catalog.model_to_json model))
                        snapshot.models) );
               ] ))
         catalog)
  in
  let model_map =
    Json.Object
      (List.map
         (fun (snapshot : Models_catalog.snapshot) ->
           ( snapshot.provider.id,
             Json.Object
               (List.map
                  (fun (model : Models_catalog.model_info) ->
                    (model.id, Models_catalog.model_to_json model))
                  snapshot.models) ))
         catalog)
  in
  Json.Object
    [
      ( "agent",
        Json.Object
          (("agents", agent_map)
          ::
          (match agents.default with
           | Some default -> [ ("default", Json.String default) ]
           | None -> [])) );
      ( "command",
        Json.Object
          (List.map
             (fun (name, description) ->
               ( name,
                 Json.Object
                   (("name", Json.String name)
                   ::
                   (match description with
                    | Some description ->
                        [ ("description", Json.String description) ]
                    | None -> [])) ))
             commands) );
      ("provider", provider_map);
      ("model", Json.Object [ ("models", model_map) ]);
    ]

let string_field name value =
  Option.bind (Json.find name value) Json.as_string

let bool_field name value =
  match Json.find name value with Some (Json.Bool flag) -> Some flag | _ -> None

(* Merge one plugin's transform snapshot back into the registries.
   Agents: fields the snapshot carries overlay the existing info
   (new ids start from Agent.default_info); a snapshot agent list
   is the full seeded list, so ids missing from it were removed.
   Providers/models: snapshot records replace by id, missing
   providers/models were removed. Commands replace by name.
   Returns (agents, catalog, commands, default_model). *)
let merge_transforms ~agents ~catalog ~commands transforms =
  let agents =
    match Json.find "agent" transforms with
    | None -> agents
    | Some agent_state -> (
        match Json.find "agents" agent_state with
        | Some (Json.Array entries) ->
            let merged =
              List.filter_map
                (fun entry ->
                  match string_field "id" entry with
                  | None -> None
                  | Some id ->
                      let base =
                        match Agent.get agents id with
                        | Some existing -> existing
                        | None -> Agent.default_info id
                      in
                      let model =
                        match Json.find "model" entry with
                        | Some model_json -> (
                            match
                              ( string_field "providerID" model_json,
                                string_field "id" model_json )
                            with
                            | Some provider_id, Some model_id ->
                                Some
                                  {
                                    Model_ref.provider_id;
                                    model_id;
                                    variant =
                                      string_field "variant" model_json;
                                  }
                            | _ -> base.model)
                        | None -> base.model
                      in
                      Some
                        {
                          base with
                          Agent.name =
                            Option.value (string_field "name" entry)
                              ~default:base.name;
                          description =
                            (match string_field "description" entry with
                             | Some _ as value -> value
                             | None -> base.description);
                          system =
                            (match string_field "system" entry with
                             | Some _ as value -> value
                             | None -> base.system);
                          mode =
                            (match string_field "mode" entry with
                             | Some "subagent" -> Agent.Subagent
                             | Some "primary" -> Agent.Primary
                             | Some "all" -> Agent.All
                             | _ -> base.mode);
                          hidden =
                            Option.value (bool_field "hidden" entry)
                              ~default:base.hidden;
                          model;
                        })
                entries
            in
            {
              Agent.agents = merged;
              default =
                (match string_field "default" agent_state with
                 | Some _ as value -> value
                 | None -> agents.default);
            }
        | _ -> agents)
  in
  let catalog =
    match Json.find "provider" transforms with
    | Some (Json.Array records) when records <> [] ->
        List.filter_map
          (fun record ->
            match Json.find "provider" record with
            | Some provider_json -> (
                match Models_catalog.provider_of_json provider_json with
                | Some provider ->
                    let existing =
                      List.find_opt
                        (fun (snapshot : Models_catalog.snapshot) ->
                          snapshot.provider.id = provider.id)
                        catalog
                    in
                    let models =
                      match Json.find "models" record with
                      | Some (Json.Array entries) ->
                          List.filter_map Models_catalog.model_of_json entries
                      | _ ->
                          Option.value
                            (Option.map
                               (fun (snapshot : Models_catalog.snapshot) ->
                                 snapshot.models)
                               existing)
                            ~default:[]
                    in
                    Some
                      {
                        Models_catalog.provider;
                        models;
                        environment =
                          Option.value
                            (Option.map
                               (fun (snapshot : Models_catalog.snapshot) ->
                                 snapshot.environment)
                               existing)
                            ~default:[];
                      }
                | None -> None)
            | None -> None)
          records
    | _ -> catalog
  in
  let catalog, default_model =
    match Json.find "model" transforms with
    | None -> (catalog, None)
    | Some model_state ->
        let catalog =
          match Json.find "models" model_state with
          | Some (Json.Object by_provider) ->
              List.map
                (fun (snapshot : Models_catalog.snapshot) ->
                  match List.assoc_opt snapshot.provider.id by_provider with
                  | Some (Json.Array entries) ->
                      {
                        snapshot with
                        Models_catalog.models =
                          List.filter_map Models_catalog.model_of_json entries;
                      }
                  | _ -> snapshot)
                catalog
          | _ -> catalog
        in
        let default_model =
          match Json.find "defaultModel" model_state with
          | Some value -> (
              match
                (string_field "providerID" value, string_field "modelID" value)
              with
              | Some provider_id, Some model_id ->
                  Some { Model_ref.provider_id; model_id; variant = None }
              | _ -> None)
          | None -> None
        in
        (catalog, default_model)
  in
  let commands =
    match Json.find "command" transforms with
    | Some (Json.Array entries) ->
        List.fold_left
          (fun acc entry ->
            match string_field "name" entry with
            | None -> acc
            | Some name ->
                (name, string_field "description" entry)
                :: List.remove_assoc name acc)
          commands entries
        |> List.rev
    | _ -> commands
  in
  (agents, catalog, commands, default_model)

(* Load configured/discovered plugins with the seeded state and
   merge each transform snapshot back in plan order. No plugins
   planned = no host spawned, registries unchanged. *)
let plugin_generation_cache : (string * Plugin_wiring.t) option ref =
  ref None

let load_plugins ~install ~config_directories ~config_directory ~entries
    ~agents ~catalog ~commands =
  let plan =
    Plugin_wiring.plan ~config_directories ~config_directory entries
  in
  (* plugin/module.ts: package specifiers install (Npm.add) and
     load as installed {directory, name}; local targets resolve
     in place. An install failure keeps the specifier target so
     the load reports it failed, never aborting the rest. *)
  let plan =
    match install with
    | None -> plan
    | Some install ->
        {
          plan with
          items =
            List.map
              (fun (item : Plugin_wiring.plan_item) ->
                if Plugin_wiring.is_local_path item.target then item
                else
                  match install item.target with
                  | Ok (directory, name) ->
                      Plugin_wiring.installed item ~directory ~name
                  | Error _ -> item)
              plan.items;
        }
  in
  if plan.items = [] then begin
    Server_gap.clear_push_hook Server_gap.default_state;
    (agents, catalog, commands, None, None)
  end
  else
    (* Feed the seeded registries as the transform registry seed
       (core/state.ts initial state), so apply_snapshot merges over
       the real agent/command/provider/model state and later
       plugins load over the merged registry. *)
    let registry_seed = plugin_seed_state ~agents ~catalog ~commands in
    (* Generation reuse: an unchanged plan+seed reloads against the
       retained wiring (unchanged target+revision plugins keep
       running, no host respawn); a changed plan supersedes and
       disposes the previous generation. *)
    let fingerprint =
      Digest.to_hex
        (Digest.string
           (Json.to_string registry_seed
           ^ String.concat "\n"
               (List.map
                  (fun (item : Plugin_wiring.plan_item) ->
                    item.target ^ Json.to_string (Json.Object item.options))
                  plan.items)))
    in
    let wiring =
      match !plugin_generation_cache with
      | Some (cached_fingerprint, previous)
        when cached_fingerprint = fingerprint ->
          let wiring = Plugin_wiring.reload previous plan in
          plugin_generation_cache := Some (fingerprint, wiring);
          wiring
      | previous ->
          (match previous with
           | Some (_, old) -> Plugin_wiring.dispose old
           | None -> ());
          let wiring = Plugin_wiring.load ~registry_seed plan in
          Plugin_wiring.retain wiring;
          plugin_generation_cache := Some (fingerprint, wiring);
          wiring
    in
    let agents, catalog, commands, default_model =
      List.fold_left
        (fun (agents, catalog, commands, default_model)
             (plugin : Plugin_wiring.loaded_plugin) ->
          match plugin.loaded with
          | None -> (agents, catalog, commands, default_model)
          | Some loaded ->
              let agents, catalog, commands, plugin_default =
                merge_transforms ~agents ~catalog ~commands loaded.transforms
              in
              ( agents,
                catalog,
                commands,
                match plugin_default with
                | Some _ as value -> value
                | None -> default_model ))
        (agents, catalog, commands, None) wiring.plugins
    in
    (* Push hook (plugin/host.ts push + push/watcher.ts): when a
       plugin registered push/send, watcher notifications thread
       through it; only title/body/attention/data are the hook's to
       change, skip drops the send. No hook = inline send. *)
    if Plugin_wiring.has_hook_point wiring ~domain:"push" ~name:"send"
    then
      Server_gap.set_push_hook Server_gap.default_state
        (fun (notification : Push_sender.notification) ->
          let event =
            Json.Object
              [
                ("id", Json.String notification.id);
                ("type", Json.String notification.type_);
                ("sessionID", Json.String notification.session_id);
                ("directory", Json.String notification.directory);
                ("time", Json.Number (string_of_int notification.time));
                ("title", Json.String notification.title);
                ("body", Json.String notification.body);
                ("data", notification.data);
                ("attention", Json.Bool notification.attention);
                ("skip", Json.Bool false);
              ]
          in
          match
            Plugin_wiring.trigger wiring ~domain:"push" ~name:"send"
              event
          with
          | Error message -> Error message
          | Ok edited -> (
              match Json.find "skip" edited with
              | Some (Json.Bool true) -> Ok None
              | _ ->
                  let string name fallback =
                    match Json.find name edited with
                    | Some (Json.String value) -> value
                    | _ -> fallback
                  in
                  Ok
                    (Some
                       {
                         notification with
                         Push_sender.title =
                           string "title" notification.title;
                         body = string "body" notification.body;
                         attention =
                           (match Json.find "attention" edited with
                            | Some (Json.Bool value) -> value
                            | _ -> notification.attention);
                         data =
                           Option.value (Json.find "data" edited)
                             ~default:notification.data;
                       })))
    else Server_gap.clear_push_hook Server_gap.default_state;
    (agents, catalog, commands, default_model, Some wiring)

(* ---------- worktree start command (project row commands.start) ---------- *)

let worktree_project ~db ~id ~worktree : Worktree.project =
  let start_command =
    match db with
    | None -> None
    | Some db -> (
        match
          Sqlite_store.query_one db [ "commands" ]
            ("FROM project WHERE id = " ^ Sqlite_store.sql_text id)
        with
        | Ok (Some [ Some text ]) -> (
            match Json.parse text with
            | Ok value -> string_field "start" value
            | Error _ -> None)
        | _ -> None)
  in
  { Worktree.id; worktree; start_command }

(* ---------- v1 migration startup (V1Migration.layer) ---------- *)

let resolve_directory directory : V1_migration.resolved_directory option =
  if not (Sys.file_exists directory && Sys.is_directory directory) then None
  else
    let canonical, vcs =
      match Worktree.git_discover directory with
      | Some (top, _) -> (top, Some "git")
      | None -> (directory, None)
    in
    Some
      {
        V1_migration.project_id = Project_id.resolve directory;
        project_canonical = canonical;
        project_vcs = vcs;
        path = directory;
      }

let v1_options ~data_dir =
  {
    (V1_migration.default_options ~data_dir) with
    V1_migration.resolve_directory;
    on_warning =
      (fun message -> prerr_endline ("V1 migration warning: " ^ message));
  }

(* Synchronous run (tests, and the forked child below). *)
let run_v1_migration ~db_path ~data_dir =
  if db_path = ":memory:" then Ok V1_migration.Completed
  else
    match Sqlite_store.open_store ~schema:false db_path with
    | Error _ as error -> error
    | Ok db ->
        let result = V1_migration.run_layer db (v1_options ~data_dir) in
        Sqlite_store.close db;
        result

(* Server-start fork (Layer.effectDiscard + forkScoped): migration
   runs beside the server; failure is logged, never fatal.
   Double-fork so the migration grandchild is reparented and reaped
   by init: ignoring SIGCHLD here would auto-reap every later child
   of the server process and make all subsequent waitpid calls fail
   with ECHILD (git discovery, curl, sqlite3, shell tools). *)
let start_v1_migration ~db_path ~data_dir =
  if db_path <> ":memory:" && Sys.file_exists db_path then
    match Unix.fork () with
    | 0 -> (
        (match Unix.fork () with
         | 0 ->
             (try ignore (run_v1_migration ~db_path ~data_dir)
              with _ -> ())
         | _pid -> ()
         | exception Unix.Unix_error _ -> ());
        Unix._exit 0)
    | pid -> (try ignore (Unix.waitpid [] pid) with _ -> ())
    | exception Unix.Unix_error _ -> ()

(* experimental.migration.v1.status over the real database. *)
let v1_status_json ~db_path =
  if db_path = ":memory:" || not (Sys.file_exists db_path) then
    V1_migration.status_to_json V1_migration.Completed
  else
    match Sqlite_store.open_store ~schema:false db_path with
    | Error error ->
        V1_migration.status_to_json
          (V1_migration.Error (Sqlite_store.error_to_string error))
    | Ok db ->
        let status =
          match V1_migration.status db with
          | Ok status -> status
          | Error error ->
              V1_migration.Error (Sqlite_store.error_to_string error)
        in
        Sqlite_store.close db;
        V1_migration.status_to_json status

(* ---------- experimental.machine_relays (handlers/machine.ts) ---------- *)

(* schema/machine.ts isRelayUrl: http(s) URL, no controls/backslash,
   authority without userinfo, valid host labels / IPv4 / bracketed
   IPv6, port 1..65535. *)
let relay_url_valid value =
  let len = String.length value in
  let bad_char =
    let rec go i =
      i < len
      && (let c = value.[i] in
          c <= ' ' || c = '\x7f' || c = '\\' || go (i + 1))
    in
    go 0
  in
  let rest =
    if len > 8 && String.sub value 0 8 = "https://" then
      Some (String.sub value 8 (len - 8))
    else if len > 7 && String.sub value 0 7 = "http://" then
      Some (String.sub value 7 (len - 7))
    else None
  in
  match rest with
  | None -> false
  | Some _ when len = 0 || bad_char -> false
  | Some rest ->
      let authority =
        let rec find i =
          if i >= String.length rest then rest
          else if rest.[i] = '/' || rest.[i] = '?' || rest.[i] = '#' then
            String.sub rest 0 i
          else find (i + 1)
        in
        find 0
      in
      let port_valid port =
        port <> ""
        && String.for_all (fun c -> c >= '0' && c <= '9') port
        &&
        match int_of_string_opt port with
        | Some n -> n >= 1 && n <= 65535
        | None -> false
      in
      let label_valid label =
        let n = String.length label in
        n >= 1 && n <= 63
        && label.[0] <> '-'
        && label.[n - 1] <> '-'
        && String.for_all
             (fun c ->
               (c >= 'a' && c <= 'z')
               || (c >= 'A' && c <= 'Z')
               || (c >= '0' && c <= '9')
               || c = '-')
             label
      in
      let host_valid host =
        if host = "" then false
        else
          let domain =
            if host.[String.length host - 1] = '.' then
              String.sub host 0 (String.length host - 1)
            else host
          in
          if domain = "" || String.length domain > 253 then false
          else
            let labels = String.split_on_char '.' domain in
            List.for_all label_valid labels
            &&
            (* numeric TLD is not a domain (RELAY_NUMERIC_TLD) *)
            match List.rev labels with
            | tld :: _ ->
                not
                  (String.for_all (fun c -> c >= '0' && c <= '9') tld)
                || List.length labels = 4
                   && List.for_all
                        (fun part ->
                          match int_of_string_opt part with
                          | Some n -> n >= 0 && n <= 255
                          | None -> false)
                        labels
            | [] -> false
      in
      if authority = "" || String.contains authority '@' then false
      else if authority.[0] = '[' then
        match String.index_opt authority ']' with
        | None -> false
        | Some close ->
            let tail =
              String.sub authority (close + 1)
                (String.length authority - close - 1)
            in
            tail = ""
            || (String.length tail > 1 && tail.[0] = ':'
                && port_valid (String.sub tail 1 (String.length tail - 1)))
      else
        match String.rindex_opt authority ':' with
        | None -> host_valid authority
        | Some colon ->
            host_valid (String.sub authority 0 colon)
            && port_valid
                 (String.sub authority (colon + 1)
                    (String.length authority - colon - 1))

(* baseConfigMachineRelays: the last document entry whose
   experimental.machine_relays is set wins; [false] and [] disable
   relays, a list gives custom relay URLs, absent means n0 public
   relays. An invalid value falls back to the defaults, as the
   original's failed read does. *)
let machine_relays_of_entries (entries : Config_load.entry list) :
    Machine_iroh.relays =
  let rec last = function
    | [] -> None
    | Config_load.Document { info; _ } :: rest -> (
        match List.assoc_opt "experimental" info.Config.extra with
        | Some (Json.Object experimental) -> (
            match List.assoc_opt "machine_relays" experimental with
            | Some value -> (
                match last rest with
                | Some _ as later -> later
                | None -> Some value)
            | None -> last rest)
        | _ -> last rest)
    | Config_load.Integration { info; _ } :: rest -> (
        match List.assoc_opt "experimental" info.Config.extra with
        | Some (Json.Object experimental) -> (
            match List.assoc_opt "machine_relays" experimental with
            | Some value -> (
                match last rest with
                | Some _ as later -> later
                | None -> Some value)
            | None -> last rest)
        | _ -> last rest)
    | Config_load.Wellknown { info; _ } :: rest -> (
        match List.assoc_opt "experimental" info.Config.extra with
        | Some (Json.Object experimental) -> (
            match List.assoc_opt "machine_relays" experimental with
            | Some value -> (
                match last rest with
                | Some _ as later -> later
                | None -> Some value)
            | None -> last rest)
        | _ -> last rest)
    | Config_load.Directory _ :: rest -> last rest
  in
  match last entries with
  | None -> None
  | Some (Json.Bool false) -> Some []
  | Some (Json.Array items) ->
      let urls = List.filter_map Json.as_string items in
      if
        List.length urls = List.length items
        && List.for_all relay_url_valid urls
      then Some urls
      else None
  | Some _ -> None

(* ---------- OPENCODE_PTY_HANDOFF (cli/server-process.ts) ---------- *)

(* PersistentPty.Handoff schema decode of the inherited env value;
   [None] on any mismatch (the caller logs the original warning and
   persistent terminals start fresh). *)
let pty_handoff_of_string text =
  match Json.parse text with
  | Ok (Json.Object _ as value) -> (
      match
        ( Json.find "directory" value,
          Json.find "instanceID" value,
          Json.find "ticket" value,
          Json.find "expiresAt" value )
      with
      | Some (Json.String _), Some (Json.String _), Some (Json.String _),
        Some (Json.Number _) ->
          Some value
      | _ -> None)
  | _ -> None

let pty_handoff_warning =
  "Ignoring invalid PTY restart handoff; persistent terminals will \
   start fresh"

(* ---------- release channel / version (cli/version.ts) ---------- *)

(* The embedded build identity: a release build carries channel
   "latest" and its version; OPENCODE_CHANNEL / OPENCODE_VERSION in
   the build environment are what script/index.ts embeds, so the
   same values here select the same identity (preview channel from
   the branch name, preview version 0.0.0-<channel>-<build>).
   Defaults are the aligned release: latest / 2.5.1. *)
let release_identity ?env_channel ?env_version ?(branch = "latest")
    ?run_number ?run_attempt ?(now_iso = "") () =
  let channel =
    Release.channel_of ~env_channel ~env_version ~branch
  in
  let build_number =
    Release.preview_build_number ~run_number ~run_attempt ~now_iso
  in
  let version =
    match Release.version_of ~env_version ~channel ~build_number with
    | Ok version -> version
    | Error _ -> "2.5.1"
  in
  (channel, version)

(* ---------- handler error stack (cli/index.ts Cause.pretty) ---------- *)

(* An uncaught handler failure prints the pretty cause to stderr:
   "Error: <message>" followed by indented stack frames. Frames are
   the OCaml backtrace slots, rendered in the same shape. *)
let handler_error_pretty exn backtrace =
  let message =
    match exn with
    | Failure message -> message
    | Invalid_argument message -> message
    | _ -> Printexc.to_string exn
  in
  let frames =
    String.split_on_char '\n' backtrace
    |> List.filter (fun line -> String.trim line <> "")
    |> List.map (fun line -> "    at " ^ String.trim line)
  in
  String.concat "\n" (("Error: " ^ message) :: frames)
