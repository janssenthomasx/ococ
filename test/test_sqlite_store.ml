open Ocaml_opencode_lib

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let location =
  {
    Sqlite_store.project_id = "proj_test";
    directory = "/tmp/project";
    slug = "test-slug";
    version = "2.5.1";
    workspace_id = None;
    path = None;
  }

let () =
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  (* Schema shape: original table/column/index names. *)
  let schema =
    get_ok
      (Sqlite_store.exec store
         "SELECT type || ':' || name || ':' || COALESCE(sql, '') FROM \
          sqlite_master WHERE name IN ('project', 'session_v2', \
          'session_message', 'session_part', 'credential', \
          'session_message_session_seq_idx', \
          'session_v2_parent_time_updated_idx') ORDER BY name;")
    |> String.concat "\n"
  in
  List.iter
    (fun fragment ->
      assert (contains schema fragment))
    [
      "table:session_v2:";
      "`project_id` text NOT NULL";
      "`slug` text NOT NULL";
      "`directory` text NOT NULL";
      "`resume_attempts` integer DEFAULT 0 NOT NULL";
      "REFERENCES `project`(`id`) ON DELETE CASCADE";
      "table:session_message:";
      "`seq` integer NOT NULL";
      "`data` text NOT NULL";
      "table:session_part:";
      "CONSTRAINT `session_part_pk` PRIMARY KEY(`message_id`, `ordinal`)";
      "table:credential:";
      "`integration_id` text";
      "`active` integer";
      "index:session_message_session_seq_idx:";
      "index:session_v2_parent_time_updated_idx:";
    ];
  (* Foreign keys are on: a session needs its project row first. *)
  let orphan =
    Session.create ~title:"orphan" "ses_orphan"
  in
  assert (
    Result.is_error
      (Sqlite_store.put_session store ~location orphan));
  (* The failed insert killed the CLI under .bail; :memory: cannot
     respawn, so reopen a fresh store for the CRUD round-trip. *)
  Sqlite_store.close store;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok
    (Sqlite_store.upsert_project store ~id:"proj_test"
       ~worktree:"/tmp/project" ());
  (match get_ok (Sqlite_store.get_project store "proj_test") with
   | Some project ->
       assert (project.Sqlite_store.worktree = "/tmp/project")
   | None -> assert false);
  (* Session create/get/list, existing id, missing parent. *)
  let model = Message.parse_model_ref "anthropic/claude-sonnet-4#high" in
  let root =
    get_ok
      (Sqlite_store.create_session store ~title:"Alpha project"
         ~agent:"build" ~model ~location ())
  in
  let root_id = Session.id root in
  let again =
    get_ok
      (Sqlite_store.create_session store ~id:root_id ~title:"other"
         ~location ())
  in
  assert (again.Session.title = Some "Alpha project");
  assert (
    match
      Sqlite_store.create_session store ~parentID:"ses_missing" ~location ()
    with
    | Error (Sqlite_store.Not_found "ses_missing") -> true
    | _ -> false);
  let child =
    get_ok
      (Sqlite_store.create_session store ~parentID:root_id
         ~title:"alpha child" ~location ())
  in
  let other =
    get_ok
      (Sqlite_store.create_session store ~title:"Beta'); DROP TABLE \
                                                  session_v2; --"
         ~location ())
  in
  (* Injection-shaped titles are data, not SQL. *)
  assert (
    List.length (get_ok (Sqlite_store.list_sessions store ())) = 3);
  root.Session.time_updated <- 100L;
  child.Session.time_updated <- 300L;
  other.Session.time_updated <- 200L;
  List.iter
    (fun session ->
      ignore (get_ok (Sqlite_store.put_session store session)))
    [ root; child; other ];
  let ids sessions = List.map Session.id sessions in
  assert (
    ids (get_ok (Sqlite_store.list_sessions store ()))
    = [ Session.id child; Session.id other; root_id ]);
  assert (
    ids
      (get_ok
         (Sqlite_store.list_sessions store ~parent:Session_store.Root ()))
    = [ Session.id other; root_id ]);
  assert (
    ids (get_ok (Sqlite_store.children store root_id))
    = [ Session.id child ]);
  assert (
    ids (get_ok (Sqlite_store.list_sessions store ~search:"ALPHA" ()))
    = [ Session.id child; root_id ]);
  assert (
    ids
      (get_ok
         (Sqlite_store.list_sessions store ~directory:"/tmp/project"
            ~project_id:"proj_test" ~archived:false ()))
    = [ Session.id child; Session.id other; root_id ]);
  (* Model variant defaults to "default" on read (fromRow). *)
  let plain =
    get_ok
      (Sqlite_store.create_session store ~title:"plain"
         ~model:(Message.parse_model_ref "openai/gpt-x") ~location ())
  in
  (match get_ok (Sqlite_store.get_session store (Session.id plain)) with
   | Some loaded -> (
       match loaded.Session.model with
       | Some model -> assert (model.Message.variant = Some "default")
       | None -> assert false)
   | None -> assert false);
  get_ok (Sqlite_store.remove_session store (Session.id plain));
  (* Messages: append seq, assistant parts split, desc/type/limit. *)
  let user = Message.user "hello\n\"lion\" 'quoted'" in
  assert (get_ok (Sqlite_store.append_message store root_id user) = 0);
  let assistant =
    Message.assistant ~agent:"build" ~model ~finish:"stop"
      [
        Message.Text { text = "answer"; native = None };
        Message.Tool
          {
            id = "call_1";
            name = "read";
            executed = Some true;
            native = None;
            state =
              Message.Completed
                {
                  input = [ ("path", Message.String "README.md") ];
                  content = [ Message.ToolText { text = "contents" } ];
                  metadata = None;
                };
            time_created = 1000L;
            time_ran = Some 1001L;
            time_completed = Some 1002L;
          };
      ]
  in
  assert (get_ok (Sqlite_store.append_message store root_id assistant) = 1);
  let third = Message.user "three" in
  assert (get_ok (Sqlite_store.append_message store root_id third) = 2);
  (* Stored shape: data omits id/type, assistant envelope content []. *)
  let raw =
    get_ok
      (Sqlite_store.exec store
         "SELECT type || '|' || seq || '|' || data FROM session_message \
          ORDER BY seq;")
    |> String.concat "\n"
  in
  assert (contains raw "user|0|");
  assert (contains raw "\"content\":[]");
  assert (not (contains raw "\"type\":\"assistant\""));
  let part_count =
    get_ok
      (Sqlite_store.exec store
         "SELECT type || '|' || COALESCE(call_id, '-') FROM \
          session_part ORDER BY ordinal;")
  in
  assert (part_count = [ "text|-"; "tool|call_1" ]);
  let texts messages = List.map Message.text_of messages in
  assert (
    texts (get_ok (Sqlite_store.messages store root_id ()))
    = [ "three"; "answer"; "hello\n\"lion\" 'quoted'" ]);
  assert (
    texts
      (get_ok
         (Sqlite_store.messages store root_id ~order:Session_store.Asc
            ~type_:"user" ()))
    = [ "hello\n\"lion\" 'quoted'"; "three" ]);
  assert (
    List.length
      (get_ok (Sqlite_store.messages store root_id ~limit:1 ()))
    = 1);
  (* Full round-trip through get_session history. *)
  (match get_ok (Sqlite_store.get_session store root_id) with
   | Some loaded ->
       assert (Session.history loaded = [ user; assistant; third ]);
       assert (loaded.Session.title = Some "Alpha project");
       assert (loaded.Session.agent = Some "build")
   | None -> assert false);
  (match get_ok (Sqlite_store.get_message store (Message.id assistant)) with
   | Some (session_id, message) ->
       assert (session_id = root_id);
       assert (message = assistant)
   | None -> assert false);
  assert (get_ok (Sqlite_store.get_message store "msg_missing") = None);
  (* Update replaces data and parts; delete cascades parts. *)
  let updated =
    Message.assistant ~agent:"build" ~model
      [ Message.Text { text = "revised"; native = None } ]
  in
  let updated =
    match updated with
    | Message.Assistant m ->
        Message.Assistant { m with base = Message.base_of assistant }
    | _ -> assert false
  in
  assert (get_ok (Sqlite_store.update_message store root_id updated));
  assert (
    texts (get_ok (Sqlite_store.messages store root_id ~type_:"assistant" ()))
    = [ "revised" ]);
  assert (
    get_ok
      (Sqlite_store.exec store "SELECT COUNT(*) FROM session_part;")
    = [ "1" ]);
  assert (get_ok (Sqlite_store.delete_message store (Message.id updated)));
  assert (not (get_ok (Sqlite_store.delete_message store (Message.id updated))));
  assert (
    get_ok
      (Sqlite_store.exec store "SELECT COUNT(*) FROM session_part;")
    = [ "0" ]);
  assert (
    match Sqlite_store.append_message store "ses_missing" user with
    | Error (Sqlite_store.Not_found "ses_missing") -> true
    | _ -> false);
  assert (
    match Sqlite_store.messages store "ses_missing" () with
    | Error (Sqlite_store.Not_found "ses_missing") -> true
    | _ -> false);
  (* save_session replaces history wholesale. *)
  let saved = Session.create ~title:"saved" "ses_saved" in
  Session.add_user saved "one";
  Session.add_assistant ~model saved "two";
  ignore (get_ok (Sqlite_store.save_session store ~location saved));
  (match get_ok (Sqlite_store.get_session store "ses_saved") with
   | Some loaded ->
       assert (texts (Session.history loaded) = [ "one"; "two" ])
   | None -> assert false);
  (* Recursive remove: parent and child gone, sibling stays. *)
  get_ok (Sqlite_store.remove_session store root_id);
  assert (get_ok (Sqlite_store.get_session store root_id) = None);
  assert (get_ok (Sqlite_store.get_session store (Session.id child)) = None);
  assert (Option.is_some (get_ok (Sqlite_store.get_session store (Session.id other))));
  assert (
    match Sqlite_store.remove_session store root_id with
    | Error (Sqlite_store.Not_found _) -> true
    | _ -> false);
  (* Credentials: create/activate/update/remove, original ordering. *)
  let key =
    Credential.Key
      { key = "sk-test"; metadata = Some [ ("region", Json.String "us") ] }
  in
  let oauth =
    Credential.OAuth
      {
        method_id = "oauth-method";
        refresh = "refresh-token";
        access = "access-token";
        expires = 1893456000000;
        metadata = None;
      }
  in
  let first =
    get_ok
      (Sqlite_store.credential_create store ~id:"cred_1"
         ~integration_id:"anthropic" key)
  in
  assert (first.Credential.label = "default" && first.Credential.active);
  let second =
    get_ok
      (Sqlite_store.credential_create store ~id:"cred_2"
         ~integration_id:"anthropic" ~label:"work" ~activate:false oauth)
  in
  assert (not second.Credential.active);
  assert (
    List.map
      (fun (e : Credential.entry) -> e.id)
      (get_ok (Sqlite_store.credential_list store "anthropic"))
    = [ "cred_2"; "cred_1" ]);
  assert (
    Result.is_error
      (Sqlite_store.credential_create store ~id:"cred_1"
         ~integration_id:"anthropic" key));
  let external_ =
    Credential.External { method_id = "aws"; metadata = None }
  in
  let third =
    get_ok
      (Sqlite_store.credential_create store ~id:"cred_3"
         ~integration_id:"anthropic" external_)
  in
  assert third.Credential.active;
  assert (
    Option.map
      (fun (e : Credential.entry) -> e.id)
      (get_ok (Sqlite_store.credential_active store "anthropic"))
    = Some "cred_3");
  assert (get_ok (Sqlite_store.credential_activate store "cred_2"));
  assert (
    Option.map
      (fun (e : Credential.entry) -> e.id)
      (get_ok (Sqlite_store.credential_active store "anthropic"))
    = Some "cred_2");
  (* Value round-trips through the JSON text column. *)
  (match get_ok (Sqlite_store.credential_get store "cred_2") with
   | Some entry -> assert (entry.Credential.value = oauth)
   | None -> assert false);
  assert (
    get_ok
      (Sqlite_store.credential_update store "cred_1" ~label:"renamed" ()));
  assert (
    Option.map
      (fun (e : Credential.entry) -> e.label)
      (get_ok (Sqlite_store.credential_get store "cred_1"))
    = Some "renamed");
  assert (not (get_ok (Sqlite_store.credential_update store "cred_nope" ~label:"x" ())));
  (* Removing the selection promotes the newest remaining row. *)
  assert (get_ok (Sqlite_store.credential_remove store "cred_2"));
  assert (
    Option.map
      (fun (e : Credential.entry) -> e.id)
      (get_ok (Sqlite_store.credential_active store "anthropic"))
    = Some "cred_3");
  assert (not (get_ok (Sqlite_store.credential_remove store "cred_2")));
  (* Legacy NULL integration/active rows: skipped on read, removable. *)
  ignore
    (get_ok
       (Sqlite_store.exec store
          "INSERT INTO credential (id, integration_id, label, value, \
           active, time_created, time_updated) VALUES ('cred_legacy', \
           NULL, 'default', '{\"type\":\"key\",\"key\":\"old\"}', NULL, 1, \
           1);"));
  assert (get_ok (Sqlite_store.credential_get store "cred_legacy") = None);
  assert (
    List.for_all
      (fun (e : Credential.entry) -> e.id <> "cred_legacy")
      (get_ok (Sqlite_store.credential_all store)));
  assert (get_ok (Sqlite_store.credential_remove store "cred_legacy"));
  Sqlite_store.close store;
  (* File-backed store: persists across reopen, mode 0600, WAL. *)
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      ("lion-sqlite-test-" ^ string_of_int (Unix.getpid ()))
  in
  let path = Filename.concat dir "opencode.db" in
  let store = get_ok (Sqlite_store.open_store path) in
  get_ok
    (Sqlite_store.upsert_project store ~id:"proj_test"
       ~worktree:"/tmp/project" ());
  let session =
    get_ok
      (Sqlite_store.create_session store ~id:"ses_file" ~title:"on disk"
         ~location ())
  in
  ignore
    (get_ok
       (Sqlite_store.append_message store (Session.id session)
          (Message.user "persisted")));
  let journal =
    get_ok (Sqlite_store.exec store "PRAGMA journal_mode;")
  in
  assert (journal = [ "wal" ]);
  Sqlite_store.close store;
  let mode = (Unix.stat path).Unix.st_perm land 0o777 in
  assert (mode = 0o600);
  let store = get_ok (Sqlite_store.open_store path) in
  (match get_ok (Sqlite_store.get_session store "ses_file") with
   | Some loaded ->
       assert (loaded.Session.title = Some "on disk");
       assert (texts (Session.history loaded) = [ "persisted" ])
   | None -> assert false);
  Sqlite_store.close store;
  List.iter
    (fun suffix ->
      try Sys.remove (path ^ suffix) with Sys_error _ -> ())
    [ ""; "-wal"; "-shm" ];
  (try Unix.rmdir dir with Unix.Unix_error _ -> ());
  print_endline "test_sqlite_store ok"
