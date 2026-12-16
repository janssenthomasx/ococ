(* SQLite store wiring layer: the persistent counterpart of the
   in-memory [Session_store] / [Credential] stores, mirroring how
   opencode's Database layer (packages/core/src/database/database.ts
   and migration.ts) owns opencode.db for the session and credential
   services.

   Opening a store:
   - resolves the path through [Global_paths] ([open_default] applies
     OPENCODE_DB / XDG rules; a relative OPENCODE_DB joins the data
     directory and [:memory:] stays [:memory:], as in the original);
   - refuses a non-empty database with no session table, with the
     original wording "Database is not empty and has no session
     table" (migration.ts apply). Underscore-prefixed tables are
     ignored, as in the original: embedders may own those;
   - checks the [migration] journal (id TEXT PRIMARY KEY,
     time_completed INTEGER NOT NULL) against the known migration
     ids from database/migration.gen.ts. A fresh database (or one
     created by this replica's subset schema) is bootstrapped the
     original way: the journal is created and every known migration
     is marked completed. A database whose journal already exists
     but is missing known migrations is refused with
     [Migration_pending] instead of being silently marked current:
     the migration bodies themselves are not ported yet, so failing
     closed keeps an older original database intact for the original
     binary. Completed ids unknown to this build are reported in
     [migration_status.unknown] and otherwise ignored, as applyOnly
     ignores them;
   - loads sessions (with history) and credentials into the
     in-memory [Session_store.t] / [Credential.store] caches the
     rest of the replica already speaks, and writes every mutation
     through to SQLite before updating the cache.

   [:memory:] semantics: each open is a fresh empty database, data
   lives only in that connection, and [close] destroys it; reopening
   [:memory:] never resurrects it. File databases persist across
   close/reopen. Operations after [close] fail rather than silently
   respawning the connection. *)

type error =
  | Store of Sqlite_store.error
  | Migration_pending of string list
  | Database_not_empty

let error_to_string = function
  | Store error -> Sqlite_store.error_to_string error
  | Migration_pending pending ->
      "database migrations pending: " ^ String.concat ", " pending
  | Database_not_empty -> "Database is not empty and has no session table"

let ( let* ) = Result.bind
let lift result = Result.map_error (fun e -> Store e) result

(* Migration ids from packages/core/src/database/migration.gen.ts, in
   apply order. *)
let known_migrations =
  [
    "20260127222353_familiar_lady_ursula";
    "20260211171708_add_project_commands";
    "20260213144116_wakeful_the_professor";
    "20260225215848_workspace";
    "20260227213759_add_session_workspace_id";
    "20260228203230_blue_harpoon";
    "20260303231226_add_workspace_fields";
    "20260309230000_move_org_to_state";
    "20260312043431_session_message_cursor";
    "20260323234822_events";
    "20260410174513_workspace-name";
    "20260413175956_chief_energizer";
    "20260423070820_add_icon_url_override";
    "20260427172553_slow_nightmare";
    "20260428004200_add_session_path";
    "20260501142318_next_venus";
    "20260504145000_add_sync_owner";
    "20260507164347_add_workspace_time";
    "20260510033149_session_usage";
    "20260511000411_data_migration_state";
    "20260511173437_session-metadata";
    "20260601010001_normalize_storage_paths";
    "20260601202201_amazing_prowler";
    "20260602002951_lowly_union_jack";
    "20260602182828_add_project_directories";
    "20260603001617_session_message_projection_indexes";
    "20260603040000_session_message_projection_order";
    "20260603141458_session_input_inbox";
    "20260603160727_jittery_ezekiel_stane";
    "20260604172448_event_sourced_session_input";
    "20260605003541_add_session_context_snapshot";
    "20260605042240_add_context_epoch_agent";
    "20260611035744_credential";
    "20260611192811_lush_chimera";
    "20260612174303_project_dir_strategy";
    "20260622142730_simplify_session_context_epoch";
    "20260622170816_reset_v2_session_state";
    "20260622202450_simplify_session_input";
    "20260804233008_loose_psylocke";
    "20260805200742_import_legacy_credentials";
    "20260808023530_workspace_domain";
    "20260811161259_execution_claim_attempts";
    "20260812181746_session_inbox";
    "20260812213948_worktree";
    "20260819222447_session_viewed_state";
    "20260823191254_nullable_workspace_binding";
    "20260910120000_clear_v1_session_permission";
    "20260923013825_project_time_active";
    "20261007190000_azure_cli_external_credential";
    "20261010180456_project_time_archived";
    "20261024002554_session_allowance";
    "20261024175301_drop_session_allowance";
    "20261025123711_blob";
    "20261025154125_drop_session_pending";
    "20261026223005_schedule";
    "20261029002625_session_part";
    "20261029073502_session_time_busy";
    "20261029165540_schedule_checks";
    "20261030054400_job";
    "20261116043204_automation";
    "20261116181958_automation_event_position";
    "20261116213417_automation_active_index";
    "20261119211416_machine";
    "20261120004954_machine-key";
    "20261123115523_space";
    "20261125001949_artifact";
    "20261125002931_artifact-provider";
    "20261130201611_blob_catalog";
    "20261201211559_inbox_wake_on_restart";
    "20261202041631_blob_hash";
    "20261202051500_blob_hash_cleanup";
    "20261203211648_session_parent_time_updated";
    "20261206024613_codemode_repl";
    "20261206082423_codemode_repl_metadata";
    "20261209143635_add_env_secret";
    "20261209191917_session_media_blobs";
    "20261210063519_automation_timeout";
    "20261211112203_session_asset";
  ]

type migration_status = {
  known : int;
  completed : string list;
  pending : string list;
  unknown : string list;
  bootstrapped : bool;
}

(* Tables this replica's subset schema owns (lib/sqlite_store.ml). *)
let subset_tables =
  [ "project"; "session_v2"; "session_message"; "session_part"; "credential" ]

type t = {
  db : Sqlite_store.t;
  path : string;
  location : Sqlite_store.session_location;
  sessions : Session_store.t;
  mutable credentials : Credential.store;
  status : migration_status;
  mutable closed : bool;
}

let path store = store.path
let is_memory store = store.path = ":memory:"
let migration_status store = store.status
let sessions store = store.sessions
let credentials store = store.credentials
let location store = store.location

(* Default location for new session rows, matching the CLI wiring:
   project id "global:<directory>", slug is the directory basename. *)
let default_location ?(version = "2.5.1") directory : Sqlite_store.session_location =
  {
    project_id = "global:" ^ directory;
    directory;
    slug = Filename.basename directory;
    version;
    workspace_id = None;
    path = None;
  }

let ensure_open store =
  if store.closed then
    Error (Store (Sqlite_store.Sqlite_error "store is closed"))
  else Ok ()

(* --- pre-open probe -------------------------------------------------------
   Sqlite_store.open_store creates the subset schema, which would mask
   the original "not empty and has no session table" check, so an
   existing file is inspected read-only first. *)

let probe ~sqlite3 path =
  if path = ":memory:" || not (Sys.file_exists path) then Ok ([], None)
  else
    let size = (Unix.stat path).Unix.st_size in
    if size = 0 then Ok ([], None)
    else
      let run sql =
        let argv =
          [| sqlite3; "-readonly"; "-batch"; "-noheader"; "-list"; "--"; path; sql |]
        in
        try
          let ic = Unix.open_process_args_in sqlite3 argv in
          let lines = ref [] in
          (try
             while true do
               lines := input_line ic :: !lines
             done
           with End_of_file -> ());
          match Unix.close_process_in ic with
          | Unix.WEXITED 0 -> Ok (List.rev !lines)
          | _ ->
              Error
                (Store
                   (Sqlite_store.Sqlite_error
                      ("cannot read database: " ^ path)))
        with Unix.Unix_error (error, _, _) ->
          Error
            (Store
               (Sqlite_store.Sqlite_error (Unix.error_message error)))
      in
      let* tables =
        run
          "SELECT name FROM sqlite_master WHERE type = 'table' AND name \
           NOT LIKE 'sqlite_%' AND substr(name, 1, 1) <> '_';"
      in
      if List.mem "migration" tables then
        let* completed = run "SELECT id FROM migration;" in
        Ok (tables, Some completed)
      else Ok (tables, None)

let check_migrations db ~pre_tables ~pre_completed =
  let* _ =
    lift
      (Sqlite_store.exec db
         "CREATE TABLE IF NOT EXISTS \"migration\" (id TEXT PRIMARY KEY, \
          time_completed INTEGER NOT NULL);")
  in
  let* rows =
    lift (Sqlite_store.query db [ "id" ] "FROM migration ORDER BY id ASC")
  in
  let completed =
    List.filter_map (function [ Some id ] -> Some id | _ -> None) rows
  in
  let pending =
    List.filter (fun id -> not (List.mem id completed)) known_migrations
  in
  let unknown =
    List.filter (fun id -> not (List.mem id known_migrations)) completed
  in
  let status bootstrapped completed pending =
    {
      known = List.length known_migrations;
      completed;
      pending;
      unknown;
      bootstrapped;
    }
  in
  match pre_completed with
  | Some _ when pending <> [] -> Error (Migration_pending pending)
  | Some _ -> Ok (status false completed [])
  | None ->
      let ours =
        List.for_all
          (fun table -> List.mem table subset_tables)
          pre_tables
      in
      if not ours && pending <> [] then Error (Migration_pending pending)
      else
        (* Bootstrap, as migration.ts does for a fresh database: mark
           every known migration completed in the journal. *)
        let now = Message.now_ms () in
        let script =
          "BEGIN IMMEDIATE;\n"
          ^ String.concat "\n"
              (List.map
                 (fun id ->
                   "INSERT OR IGNORE INTO \"migration\" (id, \
                    time_completed) VALUES ("
                   ^ Sqlite_store.sql_text id ^ ", "
                   ^ Int64.to_string now ^ ");")
                 known_migrations)
          ^ "\nCOMMIT;"
        in
        let* _ = lift (Sqlite_store.exec db script) in
        Ok (status true known_migrations [])

(* --- cache loading -------------------------------------------------------- *)

let load_sessions db cache =
  let* listed =
    lift (Sqlite_store.list_sessions db ~limit:max_int ())
  in
  List.fold_left
    (fun acc (session : Session.t) ->
      let* () = acc in
      let* full = lift (Sqlite_store.get_session db session.Session.id) in
      ignore
        (Session_store.put cache (Option.value full ~default:session));
      Ok ())
    (Ok ()) listed

let load_credentials db =
  let* entries = lift (Sqlite_store.credential_all db) in
  let cache = Credential.create_store () in
  List.iter
    (fun (entry : Credential.entry) ->
      ignore
        (Credential.create cache ~id:entry.Credential.id
           ~label:entry.Credential.label ~activate:false
           ~integration_id:entry.Credential.integration_id
           entry.Credential.value))
    entries;
  (* Restore each integration's selection from the database, including
     a legacy NULL-active selection. *)
  let integrations =
    List.fold_left
      (fun acc (entry : Credential.entry) ->
        if List.mem entry.Credential.integration_id acc then acc
        else entry.Credential.integration_id :: acc)
      [] entries
  in
  let* () =
    List.fold_left
      (fun acc integration_id ->
        let* () = acc in
        let* active =
          lift (Sqlite_store.credential_active db integration_id)
        in
        (match active with
         | Some entry -> ignore (Credential.activate cache entry.Credential.id)
         | None -> ());
        Ok ())
      (Ok ()) integrations
  in
  Ok cache

let sync store =
  let* () = ensure_open store in
  let* () = load_sessions store.db store.sessions in
  let* credentials = load_credentials store.db in
  store.credentials <- credentials;
  Ok ()

(* --- open / close --------------------------------------------------------- *)

let open_store ?(sqlite3 = "sqlite3") ?location path =
  let* pre_tables, pre_completed = probe ~sqlite3 path in
  if
    pre_tables <> []
    && not (List.mem "session" pre_tables)
    && not (List.mem "session_v2" pre_tables)
  then Error Database_not_empty
  else
    let* db = lift (Sqlite_store.open_store ~sqlite3 path) in
    match check_migrations db ~pre_tables ~pre_completed with
    | Error error ->
        Sqlite_store.close db;
        Error error
    | Ok status -> (
        let location =
          Option.value location
            ~default:(default_location (Sys.getcwd ()))
        in
        let store =
          {
            db;
            path;
            location;
            sessions = Session_store.create_store ();
            credentials = Credential.create_store ();
            status;
            closed = false;
          }
        in
        match sync store with
        | Ok () -> Ok store
        | Error error ->
            Sqlite_store.close db;
            Error error)

(* Global_paths.db already applies OPENCODE_DB / XDG rules, including
   the [:memory:] value passing through unchanged. *)
let open_default ?sqlite3 ?location () =
  open_store ?sqlite3 ?location (Global_paths.current ()).Global_paths.db

let close store =
  if not store.closed then begin
    store.closed <- true;
    Sqlite_store.close store.db
  end

(* --- session adapter (Session_store interface, write-through) ------------- *)

let ensure_project store =
  lift
    (Sqlite_store.upsert_project store.db
       ~id:store.location.Sqlite_store.project_id
       ~worktree:store.location.Sqlite_store.directory ())

let create_session store ?id ?parentID ?agent ?model ?title () =
  let* () = ensure_open store in
  let* () = ensure_project store in
  let* session =
    lift
      (Sqlite_store.create_session store.db ?id ?parentID ?agent ?model
         ?title ~location:store.location ())
  in
  (* create returns the recorded session for an existing id; make sure
     the cache holds its full history. *)
  let* full = lift (Sqlite_store.get_session store.db session.Session.id) in
  let session = Option.value full ~default:session in
  ignore (Session_store.put store.sessions session);
  Ok session

let get_session store session_id =
  let* () = ensure_open store in
  let* session = lift (Sqlite_store.get_session store.db session_id) in
  (match session with
   | Some session -> ignore (Session_store.put store.sessions session)
   | None -> ());
  Ok session

let put_session store session =
  let* () = ensure_open store in
  let* () = ensure_project store in
  let* session =
    lift
      (Sqlite_store.save_session store.db ~location:store.location session)
  in
  ignore (Session_store.put store.sessions session);
  Ok session

let list_sessions store ?order ?parent ?search ?directory ?project_id
    ?archived ?limit () =
  let* () = ensure_open store in
  lift
    (Sqlite_store.list_sessions store.db ?order ?parent ?search ?directory
       ?project_id ?archived ?limit ())

let children store session_id =
  let* () = ensure_open store in
  lift (Sqlite_store.children store.db session_id)

let remove_session store session_id =
  let* () = ensure_open store in
  let* () = lift (Sqlite_store.remove_session store.db session_id) in
  ignore (Session_store.remove store.sessions session_id);
  Ok ()

let append_message store session_id message =
  let* () = ensure_open store in
  let* seq =
    lift (Sqlite_store.append_message store.db session_id message)
  in
  (match Session_store.get store.sessions session_id with
   | Some session -> ignore (Session.add_message session message)
   | None -> ignore (get_session store session_id));
  Ok seq

let messages store session_id ?order ?limit ?type_ () =
  let* () = ensure_open store in
  lift (Sqlite_store.messages store.db session_id ?order ?limit ?type_ ())

(* --- credential adapter (Credential interface, write-through) ------------- *)

let refresh_credentials store =
  let* credentials = load_credentials store.db in
  store.credentials <- credentials;
  Ok ()

let credential_create store ?id ?label ?activate ~integration_id value =
  let* () = ensure_open store in
  let* entry =
    lift
      (Sqlite_store.credential_create store.db ?id ?label ?activate
         ~integration_id value)
  in
  let* () = refresh_credentials store in
  Ok entry

let credential_all store =
  let* () = ensure_open store in
  lift (Sqlite_store.credential_all store.db)

let credential_list store integration_id =
  let* () = ensure_open store in
  lift (Sqlite_store.credential_list store.db integration_id)

let credential_get store id =
  let* () = ensure_open store in
  lift (Sqlite_store.credential_get store.db id)

let credential_active store integration_id =
  let* () = ensure_open store in
  lift (Sqlite_store.credential_active store.db integration_id)

let credential_activate store id =
  let* () = ensure_open store in
  let* activated = lift (Sqlite_store.credential_activate store.db id) in
  let* () = refresh_credentials store in
  Ok activated

let credential_update store id ?label ?value () =
  let* () = ensure_open store in
  let* updated =
    lift (Sqlite_store.credential_update store.db id ?label ?value ())
  in
  let* () = refresh_credentials store in
  Ok updated

let credential_remove store id =
  let* () = ensure_open store in
  let* removed = lift (Sqlite_store.credential_remove store.db id) in
  let* () = refresh_credentials store in
  Ok removed
