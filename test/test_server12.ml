open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  (* --- web-ui asset semantics (web-ui.ts) --- *)
  assert_true "static prefix" (Server9.is_static_asset_path "_assets/app.js");
  assert_true "static file" (Server9.is_static_asset_path "app_bg.wasm");
  assert_true "shell not static"
    (not (Server9.is_static_asset_path "session/abc"));
  assert_true "wasm mime"
    (Server9.asset_content_type "app_bg.wasm" = "application/wasm");
  assert_true "svg.body mime"
    (Server9.asset_content_type "i.svg.body"
    = "image/svg+xml; charset=utf-8");
  assert_true "dic mime"
    (Server9.asset_content_type "en.dic" = "text/plain; charset=utf-8");
  assert_true "brotli accept" (Server9.accepts_brotli (Some "gzip, br"));
  assert_true "brotli q0"
    (not (Server9.accepts_brotli (Some "br;q=0.0, gzip")));
  let etag =
    Server9.web_etag
      ~digest_hex:(Provider_bedrock.sha256_hex "hello") ~brotli:false
  in
  assert_true "etag quoted 18" (String.length etag = 18);
  assert_true "if-none-match star"
    (Server9.if_none_match_matches (Some "*") etag);
  assert_true "if-none-match weak"
    (Server9.if_none_match_matches (Some ("W/" ^ etag)) etag);
  assert_true "if-none-match miss"
    (not (Server9.if_none_match_matches (Some "\"nope\"") etag));
  assert_true "csp hash"
    (let csp = Server9.web_csp ~hash:"abc" () in
     String.length csp > 20
     && (let needle = "'sha256-abc'" in
         let rec find i =
           i + String.length needle <= String.length csp
           && (String.sub csp i (String.length needle) = needle
              || find (i + 1))
         in
         find 0));
  assert_true "theme script"
    (Server9.theme_preload_script
       "<script id=\"oc-theme-preload-script\">x=1</script>"
     = Some "x=1");
  assert_true "theme script src skipped"
    (Server9.theme_preload_script
       "<script src=\"a.js\" id=\"oc-theme-preload-script\">x</script>"
     = None);
  (* http layer: static 404 no-store, shell etag/304, POST 405 *)
  let req method_ path headers : Http_server.request =
    { method_; path; query = []; headers; body = "" }
  in
  let handler _ _ _ = None in
  let missing =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/_assets/app.js" [])
  in
  assert_true "static 404 before auth" (missing.status = 404);
  assert_true "static no-store"
    (List.assoc_opt "cache-control" missing.headers = Some "no-store");
  let shell =
    Http_server.handle ~password:"secret" ~handler (req "GET" "/session" [])
  in
  assert_true "shell 200 before auth" (shell.status = 200);
  assert_true "shell csp"
    (List.assoc_opt "content-security-policy" shell.headers <> None);
  let shell_etag = List.assoc "etag" shell.headers in
  let cached =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/session" [ ("if-none-match", shell_etag) ])
  in
  assert_true "shell 304" (cached.status = 304 && cached.body = "");
  let head =
    Http_server.handle ~password:"secret" ~handler (req "HEAD" "/" [])
  in
  assert_true "shell HEAD empty" (head.status = 200 && head.body = "");
  let post =
    Http_server.handle ~password:"secret" ~handler (req "POST" "/" [])
  in
  assert_true "shell POST 405" (post.status = 405);

  (* --- stats activity/models/tools SQL --- *)
  let dir = Filename.temp_file "server12" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok (Sqlite_store.upsert_project store ~id:"proj12" ~worktree:dir ());
  let location =
    {
      Sqlite_store.project_id = "proj12";
      directory = dir;
      slug = "s12";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let session =
    get_ok (Sqlite_store.create_session store ~title:"a" ~location ())
  in
  let sid = Session.id session in
  let insert id type_ seq created data =
    ignore
      (get_ok
         (Sqlite_store.exec store
            (Printf.sprintf
               "INSERT INTO session_message (id, session_id, type, seq, \
                time_created, time_updated, data) VALUES ('%s', '%s', \
                '%s', %d, %d, %d, '%s');"
               id sid type_ seq created created data)))
  in
  (* 2026-01-01T00:00:00Z = 1767225600000 *)
  insert "msg_a1" "assistant" 0 1767225600000
    {|{"cost":1.0,"model":{"providerID":"opencode","id":"m1","variant":"high"},"tokens":{"input":10,"output":5,"reasoning":1,"cache":{"read":2,"write":0}},"content":[{"type":"tool","name":"read","state":{"status":"completed"},"time":{"created":100,"ran":110,"completed":160}}]}|};
  insert "msg_a2" "assistant" 1 1767312000000
    {|{"cost":2.0,"model":{"providerID":"opencode","id":"m1","variant":"high"},"tokens":{"input":-4,"output":5,"reasoning":0,"cache":{"read":0,"write":3}},"content":[{"type":"tool","name":"read","state":{"status":"error"},"time":{"created":0,"completed":50}},{"type":"tool","state":{"status":"pending"}}]}|};
  insert "msg_u1" "user" 2 1767225600000 {|{}|};
  let from_ms = 1767225600000 and to_ms = 1767398400000 in
  (match
     Sqlite_store.stats_activity store ~session_ids:[ sid ] ~from_ms
       ~to_ms ~day_expr:"date(m.time_created / 1000, 'unixepoch')"
   with
   | Some [ ("2026-01-01", 1); ("2026-01-02", 1) ] -> ()
   | _ -> failwith "stats activity");
  (match
     Sqlite_store.stats_models store ~session_ids:[ sid ] ~from_ms ~to_ms
   with
   | Some [ model ] ->
       assert_true "model steps" (model.Sqlite_store.model_steps = 2);
       assert_true "model input clamp" (model.model_input = 10.);
       assert_true "model variant" (model.model_variant = Some "high");
       assert_true "model cost" (model.model_cost = 3.)
   | _ -> failwith "stats models");
  (match
     Sqlite_store.stats_tools store ~session_ids:[ sid ] ~from_ms ~to_ms
   with
   | Some tools ->
       let read =
         List.find
           (fun (t : Sqlite_store.stats_tool) -> t.tool_name = Some "read")
           tools
       in
       assert_true "tool calls" (read.tool_calls = 2);
       assert_true "tool succeeded" (read.tool_succeeded = 1);
       assert_true "tool failed" (read.tool_failed = 1);
       assert_true "tool durations"
         (List.sort compare read.tool_durations = [ 50.; 50. ]);
       let unnamed =
         List.find
           (fun (t : Sqlite_store.stats_tool) -> t.tool_name = None)
           tools
       in
       assert_true "unnamed unfinished" (unnamed.tool_unfinished = 1)
   | None -> failwith "stats tools");
  assert_true "stats unknown falls back"
    (Sqlite_store.stats_tools store ~session_ids:[ sid; "ses_nope" ]
       ~from_ms ~to_ms
     = None);

  (* --- asset follow queue: order + sync + deleted --- *)
  let session2 =
    get_ok (Sqlite_store.create_session store ~title:"b" ~location ())
  in
  let sid = Session.id session2 in
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state store;
  let published = ref [] in
  Server_gap.set_asset_publish state (fun type_ _sid row ->
      published := (type_, row.Sqlite_store.asset_id) :: !published);
  ignore (Server_gap.asset_follow state sid);
  let png = Filename.concat dir "pic.png" in
  let channel = open_out_bin png in
  output_string channel "png";
  close_out channel;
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
               (Message.id message) sid seq
               (String.concat "''"
                  (String.split_on_char '\''
                     (Message_json.json_to_string
                        (Message_json.to_json message)))))))
  in
  insert_synthetic 0;
  insert_synthetic 1;
  Server_gap.record_durable state ~type_:"session.synthetic"
    ~data:(Json.Object [ ("sessionID", Json.String sid) ]);
  Server_gap.record_durable state ~type_:"session.synthetic"
    ~data:(Json.Object [ ("sessionID", Json.String sid) ]);
  Server_gap.asset_follow_sync state sid;
  Server_gap.asset_follow_wait_idle state sid;
  assert_true "queue drained" (Server_gap.asset_follow_pending state sid = 0);
  let rows = get_ok (Sqlite_store.list_session_assets store sid) in
  assert_true "queued events indexed" (List.length rows = 2);
  Server_gap.record_durable state ~type_:"session.deleted"
    ~data:(Json.Object [ ("sessionID", Json.String sid) ]);
  let rec wait_unfollowed tries =
    if Server_gap.asset_following state sid && tries > 0 then begin
      Thread.delay 0.01;
      wait_unfollowed (tries - 1)
    end
  in
  wait_unfollowed 200;
  assert_true "deleted unfollows via queue"
    (not (Server_gap.asset_following state sid));

  (* --- automation expire sweep --- *)
  let state2 = Server_gap.make_state ~directory:dir () in
  let put item =
    let automations = Server_gap.collection state2 "automation" in
    automations := item :: !automations
  in
  let watch id expires =
    Json.Object
      [
        ("id", Json.String id);
        ("status", Json.String "active");
        ("directory", Json.String dir);
        ("expires", Json.Number (string_of_int expires));
        ( "trigger",
          Json.Object
            [
              ("type", Json.String "event");
              ("server", Json.String "s");
              ("event", Json.String "e");
            ] );
      ]
  in
  let timer id expires due =
    Json.Object
      [
        ("id", Json.String id);
        ("status", Json.String "active");
        ("directory", Json.String dir);
        ("expires", Json.Number (string_of_int expires));
        ("nextDueAt", Json.Number (string_of_int due));
        ("trigger", Json.Object [ ("type", Json.String "every") ]);
      ]
  in
  put (watch "watch_expired" 100000);
  put (watch "watch_live" 500000);
  put (timer "timer_late" 100000 90000);
  put (timer "timer_slot_runs" 100000 199950);
  let expired = Server_gap.automation_expire_sweep state2 ~now:200000 in
  assert_true "sweep expired set"
    (List.sort compare expired = [ "timer_late"; "watch_expired" ]);
  let status_of id =
    match Server_gap.automation_find state2 id with
    | Some item -> (
        match Json.find "status" item with
        | Some (Json.String status) -> status
        | _ -> "?")
    | None -> "missing"
  in
  assert_true "watch done" (status_of "watch_expired" = "done");
  assert_true "watch live active" (status_of "watch_live" = "active");
  assert_true "timer slot still runs"
    (status_of "timer_slot_runs" = "active");
  print_endline "test_server12 ok"
