open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let temp_dir () =
  let dir = Filename.temp_file "server6" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let string_field name json =
  match Json.find name json with Some (Json.String s) -> s | _ -> ""

let int_field name json =
  match Json.find name json with
  | Some value -> Json.as_int value
  | None -> None

let shell_item ~id ~dir ~command ?next_due () =
  Json.Object
    ([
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
           [ ("type", Json.String "shell"); ("command", Json.String command) ]
       );
       ("status", Json.String "active");
       ("runCount", Json.Number "0");
     ]
    @
    match next_due with
    | Some due -> [ ("nextDueAt", Json.Number (string_of_int due)) ]
    | None -> [])

let watch_item ~id ~dir =
  Json.Object
    [
      ("id", Json.String id);
      ("name", Json.String id);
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

let () =
  let dir = temp_dir () in
  (* --- defect response shape --- *)
  let logged = ref [] in
  Http_server.defect_log := (fun line -> logged := line :: !logged);
  let handler _ _ _ = failwith "database is locked" in
  let response =
    Http_server.handle ~handler (request_of "GET" "/api/session" ())
  in
  assert_true "defect 500" (response.status = 500);
  assert_true "defect tag" (contains response.body "\"_tag\":\"UnknownError\"");
  assert_true "defect storage message"
    (contains response.body "Storage is in use by another process");
  assert_true "defect ref shape"
    (contains response.body "\"ref\":\"err_"
    && String.length response.body > 0);
  assert_true "defect no stack in body"
    (not (contains response.body "database is locked"));
  assert_true "defect logged with route"
    (List.exists
       (fun line ->
         contains line "request failed" && contains line "route=GET /api/session")
       !logged);
  let handler _ _ _ = failwith "boom" in
  let response =
    Http_server.handle ~handler (request_of "GET" "/api/session" ())
  in
  assert_true "defect generic message"
    (contains response.body
       "Server failed to handle the request. Check server logs for details.");
  let response =
    Http_server.encode_failure_response ~kind:"Body"
      ~endpoint:"session.list" ~route:"GET /api/session"
      ~reason:(String.make 2000 'x')
  in
  assert_true "encode failure shape"
    (response.status = 500
    && contains response.body "Server failed to encode its response");
  assert_true "encode reason truncated in log"
    (List.exists (fun line -> contains line "(976 more chars)") !logged);

  (* --- lease: another owner holds it, tick runs nothing --- *)
  let db =
    match Sqlite_store.open_store (Filename.concat dir "lease.db") with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  Server_gap.attach_db state db;
  let now = now_ms () in
  Server_gap.seed state "automation"
    [ shell_item ~id:"aut_lease" ~dir ~command:"echo hi" ~next_due:(now - 1000) () ];
  let other =
    Kv.Leader_lease.make db ~key:"automation:leader" ~owner:"other-process"
      ~ttl:60_000
  in
  assert_true "other claims" (Kv.Leader_lease.claim other now);
  assert_true "follower tick empty"
    (Server_gap.automation_tick state ~now = []);
  Kv.Leader_lease.release other;
  let ran = Server_gap.automation_tick state ~now in
  assert_true "leader tick runs" (List.length ran = 1);
  assert_true "leader outcome"
    (string_field "lastOutcome" (List.hd ran) = "fired");
  (* expired lease is claimable *)
  let stale =
    Kv.Leader_lease.make db ~key:"automation:leader" ~owner:"stale" ~ttl:1
  in
  Server_gap.automation_release_leader state;
  assert_true "stale claims" (Kv.Leader_lease.claim stale (now - 10_000));
  assert_true "expired lease taken"
    (Server_gap.automation_claim state now);

  (* --- concurrency slots: 6 due sleeps overlap, max 4 at once --- *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  let marker = Filename.concat dir "overlap" in
  let command =
    Printf.sprintf
      "python3 -c \"import time,os; open('%s.'+str(os.getpid()),'w').close(); time.sleep(1)\""
      marker
  in
  Server_gap.seed state "automation"
    (List.init 6 (fun i ->
         shell_item ~id:(Printf.sprintf "aut_slot%d" i) ~dir ~command
           ~next_due:(now - 1000) ()));
  let started = Unix.gettimeofday () in
  let ran = Server_gap.automation_tick state ~now in
  let elapsed = Unix.gettimeofday () -. started in
  assert_true "all six ran" (List.length ran = 6);
  (* sequential would take >= 6s; 4 slots -> two waves ~2s *)
  assert_true "slots overlap" (elapsed < 4.5);

  (* --- watch delivery: cursor, seen dedupe, position, checkWatch --- *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  Server_gap.seed state "automation" [ watch_item ~id:"aut_watch" ~dir ];
  let event id =
    Json.Object
      [
        ("id", Json.String id);
        ("timestamp", Json.Number (string_of_int now));
        ("data", Json.Object []);
      ]
  in
  let deliver id cursor =
    Server_gap.automation_watch_deliver state "aut_watch"
      (Server_gap.Watch_event
         { event = event id; cursor = Some cursor; truncated = false })
  in
  assert_true "watch event open" (deliver "evt_1" "c1");
  let item =
    match Server_gap.automation_find state "aut_watch" with
    | Some item -> item
    | None -> failwith "watch gone"
  in
  assert_true "watch ran once" (int_field "runCount" item = Some 1);
  assert_true "watch cursor committed"
    (Server_gap.automation_watch_cursor item = Some "c1");
  assert_true "watch agent kept"
    (Server_gap.automation_watch_agent item = Some "build");
  assert_true "replay deduped" (deliver "evt_1" "c2");
  let item =
    match Server_gap.automation_find state "aut_watch" with
    | Some item -> item
    | None -> failwith "watch gone"
  in
  assert_true "replay did not rerun" (int_field "runCount" item = Some 1);
  assert_true "replay moved cursor"
    (Server_gap.automation_watch_cursor item = Some "c2");
  assert_true "position settles"
    (Server_gap.automation_watch_deliver state "aut_watch"
       (Server_gap.Watch_position { cursor = Some "c3" }));
  assert_true "pending keeps open"
    (Server_gap.automation_watch_deliver state "aut_watch"
       Server_gap.Watch_pending);
  (* checkWatch failure pauses with the original wording *)
  Server_gap.set_automation_watch_check state (fun _ _ ->
      Error "The session that authorized this watch moved or was deleted");
  assert_true "checkWatch closes" (not (deliver "evt_2" "c4"));
  let item =
    match Server_gap.automation_find state "aut_watch" with
    | Some item -> item
    | None -> failwith "watch gone"
  in
  assert_true "checkWatch paused"
    (string_field "status" item = "paused"
    && contains (string_field "lastOutput" item) "moved or was deleted");
  (* info view hides internals *)
  let info = Server_gap.automation_info state item in
  assert_true "info hides eventPosition"
    (Json.find "eventPosition" info = None);
  (* follow source feeding *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  Server_gap.seed state "automation" [ watch_item ~id:"aut_follow" ~dir ];
  Server_gap.set_automation_event_source state
    (fun server name _args cursor on_update ->
      assert_true "source server/name" (server = "srv" && name = "ping");
      assert_true "source starts from null cursor" (cursor = None);
      ignore (on_update Server_gap.Watch_pending);
      ignore
        (on_update
           (Server_gap.Watch_event
              { event = event "evt_9"; cursor = Some "c9"; truncated = true }));
      Ok ());
  (match Server_gap.automation_watch_open state "aut_follow" with
   | Ok () -> ()
   | Error message -> failwith message);
  let item =
    match Server_gap.automation_find state "aut_follow" with
    | Some item -> item
    | None -> failwith "follow gone"
  in
  assert_true "follow ran" (int_field "runCount" item = Some 1);
  assert_true "follow cursor"
    (Server_gap.automation_watch_cursor item = Some "c9");

  (* --- stats precision --- *)
  let store = Session_store.create_store () in
  let ctx = Server_handlers.make_context ~directory:dir store in
  let call path =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of "GET" path ())
  in
  let response = call "/api/experimental/session/stats?tools=bogus" in
  assert_true "stats bad tools 400" (response.status = 400);
  let response = call "/api/experimental/session/stats?from=abc" in
  assert_true "stats bad from 400" (response.status = 400);
  let response =
    call
      (Printf.sprintf
         "/api/experimental/session/stats?from=%d.5&to=%d&project=&tools=none"
         (now - 1000) (now + 1000))
  in
  assert_true "stats float range ok" (response.status = 200);
  assert_true "stats tools none" (contains response.body "\"mode\":\"none\"");
  print_endline "test_server6 ok"
