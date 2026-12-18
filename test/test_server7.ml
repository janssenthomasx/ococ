open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let temp_dir () =
  let dir = Filename.temp_file "server7" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let watch_item ~id ~dir =
  Json.Object
    [
      ("id", Json.String id);
      ("name", Json.String id);
      ("projectID", Json.String "global");
      ("sessionID", Json.String "ses_owner");
      ("directory", Json.String dir);
      ( "trigger",
        Json.Object
          [
            ("type", Json.String "event");
            ("server", Json.String "srv");
            ("event", Json.String "ping");
          ] );
      ("tz", Json.String "UTC");
      ( "action",
        Json.Object
          [
            ("type", Json.String "shell");
            ("command", Json.String "echo pong");
          ] );
      ("status", Json.String "active");
      ("runCount", Json.Number "0");
      ( "eventPosition",
        Json.Object
          [ ("agent", Json.String "build"); ("cursor", Json.Null) ] );
    ]

let timer_item ~id ~dir ~next_due =
  Json.Object
    [
      ("id", Json.String id);
      ("name", Json.String id);
      ("directory", Json.String dir);
      ( "trigger",
        Json.Object
          [
            ("type", Json.String "every");
            ("every", Json.String "5 minutes");
          ] );
      ("tz", Json.String "UTC");
      ( "action",
        Json.Object
          [ ("type", Json.String "shell"); ("command", Json.String "true") ]
      );
      ("status", Json.String "active");
      ("runCount", Json.Number "0");
      ("nextDueAt", Json.Number (string_of_int next_due));
    ]

let request_of method_ path =
  match
    Http_server.parse_request
      (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n" method_
         path)
  with
  | Ok request -> request
  | Error message -> failwith message

let () =
  let dir = temp_dir () in
  (* --- doorbell latch --- *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  assert_true "doorbell closed" (not (Server_gap.automation_wait_doorbell state 30));
  Server_gap.automation_ring_doorbell state;
  assert_true "doorbell rung" (Server_gap.automation_wait_doorbell state 30);
  Server_gap.automation_close_doorbell state;
  assert_true "doorbell reclosed"
    (not (Server_gap.automation_wait_doorbell state 30));
  (* --- nextWake / hasWork --- *)
  let now = now_ms () in
  Server_gap.seed state "automation"
    [ timer_item ~id:"aut_t" ~dir ~next_due:(now + 5_000) ];
  let wake = Server_gap.automation_next_wake_ms state ~from:now in
  assert_true "nextWake soon" (wake > 0 && wake <= 5_000);
  assert_true "has timers" (Server_gap.automation_has_active_timers state);
  assert_true "has work" (Server_gap.automation_has_work state);
  Server_gap.seed state "automation"
    [ timer_item ~id:"aut_t" ~dir ~next_due:(now + 3_600_000) ];
  assert_true "nextWake capped at MAX_SLEEP"
    (Server_gap.automation_next_wake_ms state ~from:now = 30_000);
  Server_gap.seed state "automation" [];
  assert_true "no work when empty" (not (Server_gap.automation_has_work state));
  assert_true "nextWake idle MAX_SLEEP"
    (Server_gap.automation_next_wake_ms state ~from:now = 30_000);
  (* --- scheduler step: claim, heartbeat, release when no work --- *)
  let outcome = Server_gap.automation_scheduler_step ~wait:false state in
  assert_true "step idle no work" (outcome = `Idle);
  assert_true "leadership released"
    (state.Server_gap.automation_leadership = `Follower);
  (* due timer runs through the step *)
  Server_gap.seed state "automation"
    [ timer_item ~id:"aut_t" ~dir ~next_due:(now - 1_000) ];
  let outcome = Server_gap.automation_scheduler_step ~wait:false state in
  assert_true "step ran" (outcome = `Ran || outcome = `Idle);
  (match Server_gap.automation_find state "aut_t" with
   | Some item ->
       assert_true "timer ran once"
         (Option.bind (Json.find "runCount" item) Json.as_int = Some 1)
   | None -> failwith "timer missing");
  (* --- heartbeat renews the lease --- *)
  let db_path = Filename.concat dir "test.db" in
  let db =
    match Sqlite_store.open_store db_path with
    | Ok db -> db
    | Error _ -> failwith "open db"
  in
  let state2 = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state2 db;
  assert_true "claim" (Server_gap.automation_claim state2 (now_ms ()));
  Server_gap.automation_start_heartbeat ~interval_ms:50 state2;
  Thread.delay 0.16;
  let until =
    match
      Sqlite_store.query db [ "json_extract(value, '$.until')" ]
        "FROM kv WHERE key = 'automation:leader'"
    with
    | Ok [ [ Some value ] ] -> int_of_string value
    | _ -> failwith "lease row"
  in
  assert_true "heartbeat pushed until forward" (until > now_ms () + 30_000);
  Server_gap.automation_release_leader state2;
  assert_true "release demotes"
    (state2.Server_gap.automation_leadership = `Follower);
  (* --- rewake: last admission still in inbox --- *)
  let exec sql =
    match Sqlite_store.exec db sql with
    | Ok _ -> ()
    | Error _ -> failwith ("sql: " ^ sql)
  in
  exec
    "INSERT INTO project (id, worktree, sandboxes, time_created,      time_updated) VALUES ('global', '/tmp', '[]', 1, 1);";
  exec
    "INSERT INTO session_v2 (id, project_id, slug, directory, title, \
     version, time_created, time_updated) VALUES ('ses_owner', 'global', \
     's', '/tmp', 't', '2.5.1', 1, 1);";
  exec
    "INSERT INTO session_inbox (id, session_id, type, payload, delivery, \
     enqueued_seq, time_created) VALUES ('msg_last', 'ses_owner', \
     'synthetic', '{}', 'steer', 1, 1);";
  exec
    "INSERT INTO automation (id, project_id, directory, name, status, \
     trigger, tz, action, run_count, last_message_id, time_created, \
     time_updated) VALUES ('aut_w', 'global', '/tmp', 'w', 'active', \
     '{\"type\":\"event\",\"server\":\"srv\",\"event\":\"ping\"}', \
     'UTC', '{\"type\":\"shell\",\"command\":\"true\"}', 1,      'msg_last', 1, 1);";
  let woken = ref [] in
  Server_gap.set_automation_wake state2 (fun id -> woken := id :: !woken);
  let rewoken = Server_gap.automation_rewake state2 in
  assert_true "rewake wakes owner" (rewoken = [ "ses_owner" ] && !woken = [ "ses_owner" ]);
  (* --- reconcile watches: open, deliver, close on pause --- *)
  let state3 = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state3
    (Json.Object [ ("automations", Json.Bool true) ]);
  Server_gap.seed state3 "automation" [ watch_item ~id:"aut_w" ~dir ];
  let delivered = ref 0 in
  Server_gap.set_automation_event_source state3
    (fun _server _name _args _cursor on_update ->
      incr delivered;
      ignore
        (on_update
           (Server_gap.Watch_event
              {
                event =
                  Json.Object
                    [
                      ("id", Json.String "evt_1");
                      ("timestamp", Json.String "2026-12-17T00:00:00Z");
                      ("data", Json.Object []);
                    ];
                cursor = Some "c1";
                truncated = false;
              }));
      Ok ());
  let count =
    Server_gap.automation_reconcile_watches state3 ~now:(now_ms ())
  in
  assert_true "reconcile count" (count = 1);
  Thread.delay 0.2;
  assert_true "watch source opened" (!delivered = 1);
  (match Server_gap.automation_find state3 "aut_w" with
   | Some item ->
       assert_true "watch ran"
         (Option.bind (Json.find "runCount" item) Json.as_int = Some 1)
   | None -> failwith "watch missing");
  (* paused watch is closed by reconcile and not reopened *)
  (match Server_gap.automation_find state3 "aut_w" with
   | Some item ->
       Server_gap.automation_replace state3
         (Server_gap.merge
            (Json.Object [ ("status", Json.String "paused") ])
            item)
   | None -> ());
  let count =
    Server_gap.automation_reconcile_watches state3 ~now:(now_ms ())
  in
  assert_true "reconcile paused count" (count = 0);
  assert_true "watch closed"
    (not (Server_gap.automation_watch_is_open state3 "aut_w"));
  (* --- asset query surface --- *)
  exec
    "INSERT INTO session_message (id, session_id, type, seq, time_created, \
     time_updated, data) VALUES ('msg_1', 'ses_owner', 'user', 0, 10, 10, \
     '{}'), ('msg_2', 'ses_owner', 'assistant', 1, 20, 20, '{}'), \
     ('msg_3', 'ses_owner', 'assistant', 2, 30, 30, '{}');";
  let asset id message seq position source type_ key =
    Printf.sprintf
      "INSERT INTO session_asset (id, session_id, message_id, seq, \
       position, source, type, mime, name, key, path, environment_id, \
       bytes, width, height, time_created, time_updated) VALUES ('%s', \
       'ses_owner', '%s', %d, %d, '%s', '%s', 'image/png', 'a.png', '%s', \
       '/tmp/a.png', 'local', 123, 10, 20, %d, %d);"
      id message seq position source type_ key (seq * 10) (seq * 10)
  in
  exec (asset "msg_1:file:0" "msg_1" 0 0 "user" "image" "file:local:/tmp/a.png");
  exec (asset "msg_2:tool:c1:0" "msg_2" 1 0 "tool" "image" "file:local:/tmp/a.png");
  exec (asset "msg_3:generated:0" "msg_3" 2 0 "generated" "video" "sha256:abc");
  (match Sqlite_store.list_session_assets db "ses_owner" with
   | Ok rows -> assert_true "asset rows" (List.length rows = 3)
   | Error _ -> failwith "list assets");
  (* staged revert at msg_3 hides it onward *)
  exec
    "UPDATE session_v2 SET revert = '{\"messageID\":\"msg_3\"}' WHERE id = \
     'ses_owner';";
  (match Sqlite_store.list_session_assets db "ses_owner" with
   | Ok rows -> assert_true "revert hides assets" (List.length rows = 2)
   | Error _ -> failwith "list assets revert");
  exec "UPDATE session_v2 SET revert = NULL WHERE id = 'ses_owner';";
  (* handler: flag on, filters/distinct/counts/cursor *)
  let store = Session_store.create_store () in
  let session =
    Session.create ~projectID:"global"
      ~location:{ Session.directory = dir; workspaceID = None }
      "ses_owner"
  in
  ignore (Session_store.put store session);
  let ctx = Server_handlers.make_context ~directory:dir store in
  Server_gap.attach_db Server_gap.default_state db;
  Server_gap.set_flags Server_gap.default_state
    (Json.Object [ ("session_asset", Json.Bool true) ]);
  let response =
    match
      Server_handlers.session_asset ctx
        (request_of "GET"
           "/api/experimental/session/ses_owner/asset?counts=true&distinct=true")
        [ ("sessionID", "ses_owner") ]
    with
    | Ok response -> response
    | Error response -> response
  in
  begin
    assert_true "asset handler 200" (response.Http_server.status = 200);
    assert_true "asset distinct drops dup key"
      (contains response.Http_server.body "\"counts\""
      && contains response.Http_server.body "\"image\":1"
      && contains response.Http_server.body "\"video\":1");
    assert_true "asset info shape"
      (contains response.Http_server.body "\"environmentID\":\"local\""
      && contains response.Http_server.body "\"size\":{\"width\":10")
  end;
  print_endline "test_server7 ok"
