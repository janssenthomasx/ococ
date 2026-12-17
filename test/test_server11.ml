open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  let dir = Filename.temp_file "server11" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let png = Filename.concat dir "pic.png" in
  let channel = open_out_bin png in
  output_string channel "png-bytes";
  close_out channel;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok (Sqlite_store.upsert_project store ~id:"proj11" ~worktree:dir ());
  let location =
    {
      Sqlite_store.project_id = "proj11";
      directory = dir;
      slug = "s11";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let session =
    get_ok (Sqlite_store.create_session store ~title:"a" ~location ())
  in
  let session_id = Session.id session in
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state store;

  (* --- asset follow event-driven --- *)
  let published = ref [] in
  Server_gap.set_asset_publish state (fun type_ sid row ->
      published := (type_, sid, row.Sqlite_store.asset_id) :: !published);
  ignore (Server_gap.asset_follow state session_id);
  assert_true "following" (Server_gap.asset_following state session_id);
  let insert_synthetic seq =
    let message =
      Message.synthetic
        ~metadata:
          [
            ("source", Message.String "generate_image");
            ("state", Message.String "completed");
          ]
        ("Image request finished. Saved image: " ^ png ^ " (test/image).")
    in
    ignore
      (get_ok
         (Sqlite_store.exec store
            (Printf.sprintf
               "INSERT INTO session_message (id, session_id, type, seq, \
                time_created, time_updated, data) VALUES ('%s', '%s', \
                'synthetic', %d, 1, 1, '%s');"
               (Message.id message) session_id seq
               (String.concat "''"
                  (String.split_on_char '\''
                     (Message_json.json_to_string
                        (Message_json.to_json message)))))))
  in
  insert_synthetic 0;
  (* No list call: the durable event alone indexes + publishes. *)
  Server_gap.record_durable state ~type_:"session.synthetic"
    ~data:(Json.Object [ ("sessionID", Json.String session_id) ]);
  Server_gap.asset_follow_wait_idle state session_id;
  assert_true "event published added"
    (List.exists
       (fun (type_, sid, _) ->
         type_ = "session.asset.added" && sid = session_id)
       !published);
  let rows = get_ok (Sqlite_store.list_session_assets store session_id) in
  assert_true "event indexed row" (List.length rows = 1);
  insert_synthetic 1;
  Server_gap.record_durable state ~type_:"session.execution.succeeded"
    ~data:(Json.Object [ ("sessionID", Json.String session_id) ]);
  Server_gap.asset_follow_wait_idle state session_id;
  let rows = get_ok (Sqlite_store.list_session_assets store session_id) in
  assert_true "settling indexed row" (List.length rows = 2);
  Server_gap.record_durable state ~type_:"session.deleted"
    ~data:(Json.Object [ ("sessionID", Json.String session_id) ]);
  (* deleted is queued like every event; poll for the worker. *)
  let rec wait_unfollowed tries =
    if Server_gap.asset_following state session_id && tries > 0 then begin
      Thread.delay 0.01;
      wait_unfollowed (tries - 1)
    end
  in
  wait_unfollowed 200;
  assert_true "deleted unfollows"
    (not (Server_gap.asset_following state session_id));

  (* --- automation generation guard wiring --- *)
  let gen0 = Server_gap.automation_guard_generation state in
  assert_true "claim" (Server_gap.automation_claim state 1000);
  let gen1 = Server_gap.automation_guard_generation state in
  assert_true "promote bumps generation" (gen1 = gen0 + 1);
  assert_true "renewal keeps generation"
    (Server_gap.automation_claim state 2000
    && Server_gap.automation_guard_generation state = gen1);
  Server_gap.automation_demote state;
  assert_true "demote bumps generation"
    (Server_gap.automation_guard_generation state = gen1 + 1);

  (* --- stats main SQL aggregation --- *)
  let insert_message id sid type_ seq created data =
    ignore
      (get_ok
         (Sqlite_store.exec store
            (Printf.sprintf
               "INSERT INTO session_message (id, session_id, type, seq, \
                time_created, time_updated, data) VALUES ('%s', '%s', \
                '%s', %d, %d, %d, '%s');"
               id sid type_ seq created created data)))
  in
  insert_message "msg_u1" session_id "user" 10 100 "{}";
  insert_message "msg_a1" session_id "assistant" 11 200
    {|{"cost":1.5,"tokens":{"input":10,"output":-3,"reasoning":2,"cache":{"read":4,"write":1}}}|};
  insert_message "msg_a2" session_id "assistant" 12 300
    {|{"cost":0.5,"tokens":{"input":5,"output":7,"reasoning":0,"cache":{"read":0,"write":0}}}|};
  insert_message "msg_old" session_id "assistant" 13 50
    {|{"cost":99,"tokens":{"input":99,"output":99,"reasoning":99,"cache":{"read":99,"write":99}}}|};
  (match
     Sqlite_store.stats_main_usage store ~session_ids:[ session_id ]
       ~from_ms:100 ~to_ms:400
   with
   | None -> failwith "stats main missing"
   | Some main ->
       assert_true "stats sessions" (main.Sqlite_store.main_sessions = 1);
       assert_true "stats prompts" (main.main_prompts = 1);
       assert_true "stats steps" (main.main_steps = 2);
       assert_true "stats input" (main.main_input = 15.);
       assert_true "stats output clamp" (main.main_output = 7.);
       assert_true "stats cost" (main.main_cost = 2.));
  assert_true "stats unknown session falls back"
    (Sqlite_store.stats_main_usage store
       ~session_ids:[ session_id; "ses_missing" ] ~from_ms:0 ~to_ms:400
     = None);
  print_endline "test_server11 ok"
