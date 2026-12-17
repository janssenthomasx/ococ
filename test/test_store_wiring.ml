open Ocaml_opencode_lib

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Store_wiring.error_to_string error)

let temp_db name =
  Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "lion-store-wiring-%d-%s.db" (Unix.getpid ()) name)

let remove_db path =
  List.iter
    (fun file -> try Sys.remove file with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ]

let () =
  (* :memory: opens fresh, bootstraps the migration journal, and
     write-through keeps the Session_store cache in step. *)
  let store = get_ok (Store_wiring.open_store ":memory:") in
  assert (Store_wiring.is_memory store);
  let status = Store_wiring.migration_status store in
  assert status.Store_wiring.bootstrapped;
  assert (status.Store_wiring.known = 78);
  assert (List.length status.Store_wiring.completed = 78);
  assert (status.Store_wiring.pending = []);
  assert (status.Store_wiring.unknown = []);
  let session =
    get_ok
      (Store_wiring.create_session store ~id:"ses_wiring" ~title:"Wiring" ())
  in
  assert (session.Session.id = "ses_wiring");
  assert (Session_store.get (Store_wiring.sessions store) "ses_wiring" <> None);
  (* Existing id returns the recorded session, like Session_store. *)
  let again =
    get_ok (Store_wiring.create_session store ~id:"ses_wiring" ())
  in
  assert (again.Session.title = Some "Wiring");
  (* Missing parent is Not_found, as in Session_store.create. *)
  (match
     Store_wiring.create_session store ~parentID:"ses_missing" ()
   with
   | Error (Store_wiring.Store (Sqlite_store.Not_found "ses_missing")) -> ()
   | _ -> assert false);
  let message = Message.user "hello wiring" in
  let seq = get_ok (Store_wiring.append_message store "ses_wiring" message) in
  assert (seq = 0);
  let history =
    get_ok
      (Store_wiring.messages store "ses_wiring" ~order:Session_store.Asc ())
  in
  assert (List.length history = 1);
  let listed = get_ok (Store_wiring.list_sessions store ()) in
  assert (List.length listed = 1);
  (* Credential write-through and cache selection. *)
  let entry =
    get_ok
      (Store_wiring.credential_create store ~integration_id:"anthropic"
         (Credential.Key { key = "test-key"; metadata = None }))
  in
  assert entry.Credential.active;
  let active =
    get_ok (Store_wiring.credential_active store "anthropic")
  in
  assert (Option.map (fun e -> e.Credential.id) active = Some entry.Credential.id);
  assert (
    Credential.active_entry (Store_wiring.credentials store) "anthropic"
    |> Option.map (fun e -> e.Credential.id)
    = Some entry.Credential.id);
  assert (get_ok (Store_wiring.credential_remove store entry.Credential.id));
  assert (get_ok (Store_wiring.credential_all store) = []);
  (* remove_session clears both database and cache. *)
  get_ok (Store_wiring.remove_session store "ses_wiring");
  assert (Session_store.get (Store_wiring.sessions store) "ses_wiring" = None);
  Store_wiring.close store;
  (* Operations after close fail; :memory: data does not resurrect. *)
  (match Store_wiring.list_sessions store () with
   | Error _ -> ()
   | Ok _ -> assert false);
  let fresh = get_ok (Store_wiring.open_store ":memory:") in
  assert (get_ok (Store_wiring.list_sessions fresh ()) = []);
  Store_wiring.close fresh;

  (* File database persists across close/reopen, journal included. *)
  let path = temp_db "persist" in
  remove_db path;
  let store = get_ok (Store_wiring.open_store path) in
  assert (not (Store_wiring.is_memory store));
  ignore
    (get_ok
       (Store_wiring.create_session store ~id:"ses_persist" ~title:"Keep" ()));
  ignore
    (get_ok
       (Store_wiring.append_message store "ses_persist"
          (Message.user "still here")));
  ignore
    (get_ok
       (Store_wiring.credential_create store ~id:"cred_persist"
          ~integration_id:"openai"
          (Credential.Key { key = "k"; metadata = None })));
  Store_wiring.close store;
  let store = get_ok (Store_wiring.open_store path) in
  let status = Store_wiring.migration_status store in
  assert (not status.Store_wiring.bootstrapped);
  assert (status.Store_wiring.pending = []);
  let loaded = get_ok (Store_wiring.get_session store "ses_persist") in
  (match loaded with
   | Some session ->
       assert (session.Session.title = Some "Keep");
       assert (List.length (Session.history session) = 1)
   | None -> assert false);
  assert (
    Session_store.get (Store_wiring.sessions store) "ses_persist" <> None);
  assert (
    Credential.get (Store_wiring.credentials store) "cred_persist" <> None);
  Store_wiring.close store;

  (* A journal missing known migrations upgrades in place: the
     pending migration body runs and the journal is completed. *)
  let raw = match Sqlite_store.open_store path with Ok db -> db | Error e -> failwith (Sqlite_store.error_to_string e) in
  ignore
    (Sqlite_store.exec raw
       "DELETE FROM migration WHERE id = \
        '20261211112203_session_asset';");
  Sqlite_store.close raw;
  let store = get_ok (Store_wiring.open_store path) in
  let status = Store_wiring.migration_status store in
  assert (status.Store_wiring.pending = []);
  assert (List.length status.Store_wiring.completed = 78);
  Store_wiring.close store;
  (* Restore the journal and add an unknown future id: reported, not
     fatal, mirroring applyOnly. *)
  let raw = match Sqlite_store.open_store path with Ok db -> db | Error e -> failwith (Sqlite_store.error_to_string e) in
  ignore
    (Sqlite_store.exec raw
       "INSERT OR IGNORE INTO migration (id, time_completed) VALUES \
        ('20261211112203_session_asset', 1), \
        ('20990101000000_future', 1);");
  Sqlite_store.close raw;
  let store = get_ok (Store_wiring.open_store path) in
  assert (
    (Store_wiring.migration_status store).Store_wiring.unknown
    = [ "20990101000000_future" ]);
  Store_wiring.close store;
  remove_db path;

  (* Non-empty database without a session table: original wording,
     and the file is left unmodified (no subset schema created). *)
  let path = temp_db "foreign" in
  remove_db path;
  let rc =
    Sys.command
      (Printf.sprintf "sqlite3 %s 'CREATE TABLE foo (id TEXT);'"
         (Filename.quote path))
  in
  assert (rc = 0);
  (match Store_wiring.open_store path with
   | Error Store_wiring.Database_not_empty -> ()
   | Error error -> failwith (Store_wiring.error_to_string error)
   | Ok _ -> assert false);
  assert (
    Store_wiring.error_to_string Store_wiring.Database_not_empty
    = "Database is not empty and has no session table");
  remove_db path;
  print_endline "test_store_wiring ok"
