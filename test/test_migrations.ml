open Ocaml_opencode_lib

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let get_store_ok = function
  | Ok value -> value
  | Error error -> failwith (Store_wiring.error_to_string error)

let root =
  Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "lion-migrations-%d" (Unix.getpid ()))

let mkdir_p dir =
  let rec go path =
    if path = "" || path = "." || Sys.file_exists path then ()
    else begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

let write_file path content =
  mkdir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let exec_ok db script = ignore (get_ok (Sqlite_store.exec db script))

let query_one db columns rest = get_ok (Sqlite_store.query_one db columns rest)

let scalar db expr rest =
  match query_one db [ expr ] rest with
  | Some [ Some value ] -> value
  | _ -> failwith ("no scalar for " ^ expr)

let table_exists db name =
  scalar db "count(*)"
    ("FROM sqlite_master WHERE type = 'table' AND name = "
    ^ Sqlite_store.sql_text name)
  = "1"

let journal_count db = int_of_string (scalar db "count(*)" "FROM migration")

let () =
  mkdir_p root;
  (* Registry: 78 migrations, migration.gen.ts order, unique ids. *)
  assert (List.length Migrations.all = 78);
  assert (List.length Migrations.ids = 78);
  assert (
    List.hd Migrations.ids = "20260127222353_familiar_lady_ursula");
  assert (
    List.nth Migrations.ids 77 = "20261211112203_session_asset");
  assert (
    List.length (List.sort_uniq String.compare Migrations.ids) = 78);
  assert (Migrations.ids = Store_wiring.known_migrations);
  let declarative =
    List.filter
      (fun m ->
        match m.Migrations.body with
        | Migrations.Statements _ -> true
        | Migrations.Imperative _ -> false)
      Migrations.all
  in
  assert (List.length declarative = 70);

  (* Full replay from an empty database: every body runs, in order,
     and a second apply is a no-op. *)
  let data_dir = Filename.concat root "data-empty" in
  mkdir_p data_dir;
  let path = Filename.concat root "replay.db" in
  let db = get_ok (Sqlite_store.open_store ~schema:false path) in
  let applied = get_ok (Migrations.apply ~data_dir db) in
  assert (applied = Migrations.ids);
  assert (journal_count db = 78);
  List.iter
    (fun table ->
      assert (table_exists db table))
    [
      "project";
      "session_v2";
      "session_message";
      "session_part";
      "credential";
      "kv";
      "workspace";
      "event";
      "blob_v2";
      "automation";
      "machine";
      "session_asset";
      "session_inbox";
      "worktree";
    ];
  (* Tables dropped along the way stay dropped. *)
  List.iter
    (fun table -> assert (not (table_exists db table)))
    [ "data_migration"; "session_context_epoch"; "session_input";
      "session_pending" ];
  assert (get_ok (Migrations.apply ~data_dir db) = []);
  Sqlite_store.close db;

  (* Drizzle journal seeding, named form: journal emptied, legacy
     journal names every migration, nothing replays. *)
  let db = get_ok (Sqlite_store.open_store ~schema:false path) in
  exec_ok db "DELETE FROM migration;";
  exec_ok db
    "CREATE TABLE __drizzle_migrations (id INTEGER PRIMARY KEY, hash \
     TEXT, created_at INTEGER, name TEXT);";
  List.iter
    (fun id ->
      exec_ok db
        ("INSERT INTO __drizzle_migrations (hash, created_at, name) \
          VALUES ('x', 1, "
        ^ Sqlite_store.sql_text id ^ ");"))
    Migrations.ids;
  assert (get_ok (Migrations.apply ~data_dir db) = []);
  assert (journal_count db = 78);
  Sqlite_store.close db;

  (* Drizzle journal seeding, timestamp form: created_at prefixes
     resolve to migration ids; an unmatched timestamp is the
     original error. *)
  let db = get_ok (Sqlite_store.open_store ~schema:false path) in
  exec_ok db "DELETE FROM migration; DELETE FROM __drizzle_migrations;";
  exec_ok db
    "CREATE TABLE __drizzle_migrations_ts (id INTEGER PRIMARY KEY, \
     hash TEXT, created_at INTEGER);";
  exec_ok db "DROP TABLE __drizzle_migrations;";
  exec_ok db
    "ALTER TABLE __drizzle_migrations_ts RENAME TO \
     __drizzle_migrations;";
  List.iter
    (fun id ->
      let p = String.sub id 0 14 in
      let stamp =
        Printf.sprintf "%s-%s-%s %s:%s:%s" (String.sub p 0 4)
          (String.sub p 4 2) (String.sub p 6 2) (String.sub p 8 2)
          (String.sub p 10 2) (String.sub p 12 2)
      in
      exec_ok db
        ("INSERT INTO __drizzle_migrations (hash, created_at) VALUES \
          ('x', CAST(strftime('%s', "
        ^ Sqlite_store.sql_text stamp
        ^ ") AS INTEGER) * 1000);"))
    Migrations.ids;
  assert (get_ok (Migrations.apply ~data_dir db) = []);
  assert (journal_count db = 78);
  exec_ok db "DELETE FROM migration;";
  exec_ok db
    "INSERT INTO __drizzle_migrations (hash, created_at) VALUES \
     ('x', 0);";
  (match Migrations.apply ~data_dir db with
   | Error (Sqlite_store.Sqlite_error message) ->
       assert (
         message
         = "Legacy migration timestamp 0 does not match any known \
            migration")
   | _ -> assert false);
  Sqlite_store.close db;

  (* A failing migration rolls back and stops the run: journal rows
     for it and everything after stay missing. *)
  let path2 = Filename.concat root "replay2.db" in
  let db = get_ok (Sqlite_store.open_store ~schema:false path2) in
  ignore (get_ok (Migrations.apply ~data_dir db));
  exec_ok db
    "DELETE FROM migration WHERE id IN \
     ('20260211171708_add_project_commands', \
     '20260213144116_wakeful_the_professor');";
  (match Migrations.apply ~data_dir db with
   | Error _ -> ()
   | Ok _ -> assert false);
  assert (journal_count db = 76);
  Sqlite_store.close db;

  (* Old database upgrade through Store_wiring: only the first
     migration applied, with live rows; opening upgrades the rest
     instead of refusing. *)
  let old_path = Filename.concat root "old.db" in
  let db = get_ok (Sqlite_store.open_store ~schema:false old_path) in
  let first = List.hd Migrations.all in
  (match first.Migrations.body with
   | Migrations.Statements statements ->
       List.iter (exec_ok db) statements
   | Migrations.Imperative _ -> assert false);
  exec_ok db
    "CREATE TABLE migration (id TEXT PRIMARY KEY, time_completed \
     INTEGER NOT NULL);";
  exec_ok db
    ("INSERT INTO migration VALUES ("
    ^ Sqlite_store.sql_text first.Migrations.id
    ^ ", 1);");
  exec_ok db
    "INSERT INTO project (id, worktree, time_created, time_updated, \
     sandboxes) VALUES ('prj_old', '/tmp/old', 1, 1, '[]');";
  exec_ok db
    "INSERT INTO session (id, project_id, slug, directory, title, \
     version, time_created, time_updated) VALUES ('ses_old', \
     'prj_old', 'old', '/tmp/old', 'Old', '1', 1, 1);";
  Sqlite_store.close db;
  let store = get_store_ok (Store_wiring.open_store ~data_dir old_path) in
  let status = Store_wiring.migration_status store in
  assert (status.Store_wiring.known = 78);
  assert (status.Store_wiring.pending = []);
  assert (List.length status.Store_wiring.completed = 78);
  assert (not status.Store_wiring.bootstrapped);
  Store_wiring.close store;
  let db = get_ok (Sqlite_store.open_store ~schema:false old_path) in
  assert (journal_count db = 78);
  assert (
    scalar db "worktree" "FROM project WHERE id = 'prj_old'" = "/tmp/old");
  assert (table_exists db "session_v2");
  assert (table_exists db "session_asset");
  Sqlite_store.close db;

  (* Legacy credentials: api/oauth/wellknown import, invalid entries
     skipped, existing integration not overwritten, wellknown
     origins recorded in kv. *)
  let cred_dir = Filename.concat root "data-cred" in
  mkdir_p cred_dir;
  write_file
    (Filename.concat cred_dir "auth.json")
    {|{
  "anthropic": {"type": "api", "key": "sk-ant-test", "metadata": {"a": "b"}},
  "openai": {"type": "oauth", "refresh": "r1", "access": "a1", "expires": 123, "accountId": "acct"},
  "github-copilot": {"type": "oauth", "refresh": "r2", "access": "a2", "expires": 0},
  "https://example.com/": {"type": "wellknown", "key": "k", "token": "tok"},
  "broken": {"type": "api"},
  "also-broken": 42
}|};
  let cred_path = Filename.concat root "cred.db" in
  let store =
    get_store_ok (Store_wiring.open_store ~data_dir:cred_dir cred_path)
  in
  let entries = get_store_ok (Store_wiring.credential_all store) in
  assert (List.length entries = 4);
  let by_integration id =
    List.find
      (fun e -> e.Credential.integration_id = id)
      entries
  in
  (match (by_integration "anthropic").Credential.value with
   | Credential.Key { key = "sk-ant-test"; metadata = Some [ ("a", Json.String "b") ] } ->
       ()
   | _ -> assert false);
  (match (by_integration "openai").Credential.value with
   | Credential.OAuth
       {
         method_id = "chatgpt-browser";
         refresh = "r1";
         expires = 123;
         metadata = Some [ ("accountID", Json.String "acct") ];
         _;
       } ->
       ()
   | _ -> assert false);
  (match (by_integration "github-copilot").Credential.value with
   | Credential.OAuth { method_id = "device"; _ } -> ()
   | _ -> assert false);
  (match (by_integration "https://example.com").Credential.value with
   | Credential.Key { key = "tok"; _ } -> ()
   | _ -> assert false);
  Store_wiring.close store;
  let db = get_ok (Sqlite_store.open_store ~schema:false cred_path) in
  assert (
    scalar db "value" "FROM kv WHERE key = 'wellknown:sources'"
    = {|["https://example.com"]|});
  Sqlite_store.close db;

  (* Blob chain: a legacy blob file is adopted by blob_catalog,
     hashed and linked by blob_hash, and the id-named file removed
     by blob_hash_cleanup. *)
  let blob_dir = Filename.concat root "data-blob" in
  let blob_id = "blob_0123456789abABCDEFGHIJKLMN" in
  assert (Migrations.is_blob_id blob_id);
  assert (not (Migrations.is_blob_id "blob_short"));
  let png = "\x89PNG\r\n\x1a\n" ^ String.make 100 'x' in
  write_file
    (Filename.concat (Filename.concat blob_dir "blobs") blob_id)
    png;
  write_file
    (Filename.concat (Filename.concat blob_dir "blobs") "not-a-blob")
    "junk";
  let blob_path = Filename.concat root "blob.db" in
  let db = get_ok (Sqlite_store.open_store ~schema:false blob_path) in
  ignore (get_ok (Migrations.apply ~data_dir:blob_dir db));
  let hash = Provider_bedrock.sha256_hex png in
  assert (
    scalar db "hash" ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text blob_id)
    = hash);
  assert (
    scalar db "mime" ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text blob_id)
    = "image/png");
  assert (
    scalar db "bytes"
      ("FROM blob_v2 WHERE id = " ^ Sqlite_store.sql_text blob_id)
    = string_of_int (String.length png));
  assert (
    Sys.file_exists
      (Filename.concat (Filename.concat blob_dir "blobs") hash));
  assert (
    not
      (Sys.file_exists
         (Filename.concat (Filename.concat blob_dir "blobs") blob_id)));
  Sqlite_store.close db;

  (* session_asset draft lineage: draft journal id present and
     automation.timeout dropped; re-running the migration discards
     the draft table and restores timeout. *)
  let db = get_ok (Sqlite_store.open_store ~schema:false blob_path) in
  exec_ok db
    "DELETE FROM migration WHERE id = \
     '20261211112203_session_asset';";
  exec_ok db
    "INSERT INTO migration VALUES ('20261211110435_session_asset', \
     1);";
  exec_ok db "ALTER TABLE automation DROP COLUMN timeout;";
  let applied = get_ok (Migrations.apply ~data_dir:blob_dir db) in
  assert (applied = [ "20261211112203_session_asset" ]);
  assert (table_exists db "session_asset");
  assert (
    scalar db "count(*)"
      "FROM pragma_table_info('automation') WHERE name = 'timeout'"
    = "1");
  Sqlite_store.close db;

  (* Media sniffing spot checks (media-type.ts). *)
  assert (Migrations.detect_media_type png = Some "image/png");
  assert (Migrations.detect_media_type "%PDF-1.7" = Some "application/pdf");
  assert (Migrations.detect_media_type "hello" = None);
  assert (
    Migrations.detect_media_type "\x00\x00\x00\x18ftypisom"
    = Some "video/mp4");

  (* loose_psylocke pre-split V2 marker path: session renamed in
     place to session_v2, V1-only history refused. *)
  let marker_path = Filename.concat root "marker.db" in
  let db = get_ok (Sqlite_store.open_store ~schema:false marker_path) in
  exec_ok db
    "CREATE TABLE project (id text PRIMARY KEY, worktree text NOT \
     NULL, time_created integer NOT NULL, time_updated integer NOT \
     NULL, sandboxes text NOT NULL);";
  exec_ok db
    "CREATE TABLE session (id text PRIMARY KEY, project_id text NOT \
     NULL, workspace_id text, parent_id text, slug text NOT NULL, \
     directory text NOT NULL, title text, version text NOT NULL, \
     time_created integer NOT NULL, time_updated integer NOT NULL, \
     time_suspended integer);";
  exec_ok db
    "CREATE TABLE message (id text PRIMARY KEY, session_id text NOT \
     NULL, time_created integer NOT NULL, time_updated integer NOT \
     NULL, data text NOT NULL);";
  exec_ok db
    "CREATE TABLE session_message (id text PRIMARY KEY, session_id \
     text NOT NULL, type text NOT NULL, seq integer NOT NULL, \
     time_created integer NOT NULL, time_updated integer NOT NULL, \
     data text NOT NULL);";
  exec_ok db
    "CREATE TABLE migration (id TEXT PRIMARY KEY, time_completed \
     INTEGER NOT NULL);";
  List.iter
    (fun id ->
      if id <> "20260804233008_loose_psylocke" then
        exec_ok db
          ("INSERT INTO migration VALUES ("
          ^ Sqlite_store.sql_text id ^ ", 1);"))
    Migrations.ids;
  exec_ok db
    "INSERT INTO migration VALUES \
     ('20260730195856_optional_session_title', 1);";
  exec_ok db
    "INSERT INTO session (id, project_id, slug, directory, version, \
     time_created, time_updated) VALUES ('ses_v2', 'prj', 's', \
     '/tmp', '2', 1, 1);";
  exec_ok db
    "INSERT INTO message VALUES ('msg_1', 'ses_v2', 1, 1, '{}');";
  (* V1-only history: message with no session_message projection. *)
  (match Migrations.apply ~data_dir db with
   | Error (Sqlite_store.Sqlite_error message) ->
       assert (
         message
         = "Previous V2 database contains V1-only session history")
   | _ -> assert false);
  exec_ok db
    "INSERT INTO session_message VALUES ('msg_1', 'ses_v2', 'user', \
     1, 1, 1, '{}');";
  let applied = get_ok (Migrations.apply ~data_dir db) in
  assert (applied = [ "20260804233008_loose_psylocke" ]);
  assert (table_exists db "session_v2");
  assert (not (table_exists db "session"));
  assert (
    scalar db "id" "FROM session_v2 WHERE id = 'ses_v2'" = "ses_v2");
  Sqlite_store.close db;

  print_endline "test_migrations ok"
