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
     created by this replica's schema bootstrap) is bootstrapped the
     original way: the journal is created, every known migration
     is marked completed, and legacy auth.json credentials are
     imported. Any other existing database is upgraded in place by
     [Migrations.apply] (migration.ts applyOnly: Drizzle journal
     seeding, then each pending migration body in its own
     transaction) before the full schema is opened, so an older
     original database upgrades instead of being refused.
     Completed ids unknown to this build are reported in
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
   apply order (lib/migrations.ml). *)
let known_migrations = Migrations.ids

type migration_status = {
  known : int;
  completed : string list;
  pending : string list;
  unknown : string list;
  bootstrapped : bool;
}

(* Tables the full schema.gen.ts bootstrap owns (lib/sqlite_store.ml),
   plus the migration journal. *)
let subset_tables = "migration" :: Sqlite_store.full_tables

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
let db store = store.db

let set_media_blob store ~enabled ~blob_dir =
  Sqlite_store.set_media_blob store.db ~enabled ~blob_dir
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
   Sqlite_store.open_store creates the full schema, which would mask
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

let subset_only tables =
  List.for_all (fun table -> List.mem table subset_tables) tables

let status_of completed bootstrapped =
  {
    known = List.length known_migrations;
    completed;
    pending =
      List.filter
        (fun id -> not (List.mem id completed))
        known_migrations;
    unknown =
      List.filter (fun id -> not (List.mem id known_migrations)) completed;
    bootstrapped;
  }

(* Fresh database (or this replica's schema bootstrap without a
   journal): bootstrap as migration.ts apply does for an empty
   database -- full schema.gen.ts schema created by open_store,
   journal created, every known migration marked completed,
   legacy auth.json credentials imported. *)
let bootstrap db ~data_dir =
  let* _ =
    lift
      (Sqlite_store.exec db
         "CREATE TABLE IF NOT EXISTS \"migration\" (id TEXT PRIMARY           KEY, time_completed INTEGER NOT NULL);")
  in
  let now = Message.now_ms () in
  let script =
    "BEGIN IMMEDIATE;\n"
    ^ String.concat "\n"
        (List.map
           (fun id ->
             "INSERT OR IGNORE INTO \"migration\" (id, \
              time_completed) VALUES ("
             ^ Sqlite_store.sql_text id ^ ", " ^ Int64.to_string now
             ^ ");")
           known_migrations)
    ^ "\nCOMMIT;"
  in
  let* _ = lift (Sqlite_store.exec db script) in
  let* () =
    lift
      (Migrations.import_legacy_credentials
         { Migrations.db; data_dir }
         (Filename.concat data_dir "auth.json"))
  in
  Ok (status_of known_migrations true)

(* Existing database: run pending migration bodies in place
   (migration.ts applyOnly), on a connection without the full
   schema pre-created. *)
let upgrade db ~data_dir =
  let* _applied = lift (Migrations.apply ~data_dir db) in
  let* rows =
    lift (Sqlite_store.query db [ "id" ] "FROM migration ORDER BY id ASC")
  in
  let completed =
    List.filter_map (function [ Some id ] -> Some id | _ -> None) rows
  in
  Ok (status_of completed false)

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

let open_store ?(sqlite3 = "sqlite3") ?location ?data_dir path =
  let data_dir =
    Option.value data_dir
      ~default:(Global_paths.current ()).Global_paths.data
  in
  let* pre_tables, pre_completed = probe ~sqlite3 path in
  if
    pre_tables <> []
    && not (List.mem "session" pre_tables)
    && not (List.mem "session_v2" pre_tables)
  then Error Database_not_empty
  else
    let fresh = pre_completed = None && subset_only pre_tables in
    let* db, status =
      if fresh then
        let* db = lift (Sqlite_store.open_store ~sqlite3 path) in
        match bootstrap db ~data_dir with
        | Ok status -> Ok (db, status)
        | Error error ->
            Sqlite_store.close db;
            Error error
      else
        (* Upgrade first, without schema tables pre-created, then
           reopen with the full schema. *)
        let* raw =
          lift (Sqlite_store.open_store ~sqlite3 ~schema:false path)
        in
        let upgraded = upgrade raw ~data_dir in
        Sqlite_store.close raw;
        let* status = upgraded in
        let* db = lift (Sqlite_store.open_store ~sqlite3 path) in
        Ok (db, status)
    in
    let location =
      Option.value location ~default:(default_location (Sys.getcwd ()))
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
        Error error

(* Global_paths.db already applies OPENCODE_DB / XDG rules, including
   the [:memory:] value passing through unchanged. *)
let open_default ?sqlite3 ?location ?data_dir () =
  open_store ?sqlite3 ?location ?data_dir
    (Global_paths.current ()).Global_paths.db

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
  (match Session_store.remove store.sessions session_id with
   | Ok () -> ()
   | Error _ ->
       (* Deleted settles pending asks/forms even when the session
          lived only in the database, not the in-memory store. *)
       ignore (Session_execution.interrupt session_id);
       Permission.reject_session session_id;
       Session_execution.settle_asks session_id;
       if not (Session_execution.is_owner session_id) then
         Session_execution.await_idle session_id;
       Background_jobs.cancel_session session_id;
       Session_environment.clear Session_environment.global session_id;
       Session_execution.notify_deleted session_id);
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

let instruction_entries store session_id =
  let* () = ensure_open store in
  lift (Sqlite_store.instruction_entries store.db session_id)

let instruction_entry_put store session_id key value =
  let* () = ensure_open store in
  lift (Sqlite_store.instruction_entry_put store.db session_id key value)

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
