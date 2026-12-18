open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub haystack i m = needle || go (i + 1))
  in
  go 0

let () =
  (* --- serve SSE tool progress (session.tool.progress) --- *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  Server_events.tool_progress producer ~session_id:"ses_1"
    ~assistant_message_id:"msg_1" ~id:"call_1"
    ~metadata:
      (Json.Object
         [ ("toolCalls", Json.Number "2"); ("files", Json.Array []) ]);
  (match Server_sse.poll sub with
   | Some (Ok frame) ->
       assert_true "progress frame type"
         (contains frame "session.tool.progress");
       assert_true "progress frame ids"
         (contains frame "\"sessionID\":\"ses_1\""
         && contains frame "\"assistantMessageID\":\"msg_1\""
         && contains frame "\"id\":\"call_1\"");
       assert_true "progress frame metadata"
         (contains frame "\"toolCalls\":2")
   | _ -> failwith "progress frame missing");
  assert_true "progress ephemeral not durable"
    (not (Protocol.is_durable_event_type "session.tool.progress"));

  (* --- session-view execution wiring --- *)
  let session = Session.create "ses_view" in
  Session_view.apply_execution session ~now:1000L ~outcome:"succeeded"
    ~reason:"user";
  assert_true "execution idle+outcome"
    (session.Session.time_idle = Some 1000L
    && session.Session.outcome = Some "succeeded");
  (* same millisecond terminal still advances (unread strict) *)
  Session_view.apply_execution session ~now:1000L ~outcome:"failed"
    ~reason:"user";
  assert_true "execution advance same ms"
    (session.Session.time_idle = Some 1001L
    && session.Session.outcome = Some "failed");
  Session_view.apply_execution session ~now:2000L
    ~outcome:"interrupted" ~reason:"shutdown";
  assert_true "interrupted shutdown unchanged"
    (session.Session.time_idle = Some 1001L
    && session.Session.outcome = Some "failed");
  Session_view.apply_execution session ~now:2000L
    ~outcome:"interrupted" ~reason:"user";
  assert_true "interrupted user sets idle"
    (session.Session.time_idle = Some 2000L
    && session.Session.outcome = Some "interrupted");
  (* record_turn_failure terminal *)
  let failed = Session.create "ses_fail" in
  Session.record_turn_failure failed "boom";
  assert_true "turn failure idle+outcome"
    (failed.Session.time_idle <> None
    && failed.Session.outcome = Some "failed");
  (* view watermark after execution *)
  (match failed.Session.time_idle with
   | Some idle ->
       Session_view.apply_view failed ~idle;
       assert_true "viewed copies idle"
         (failed.Session.time_viewed = Some idle)
   | None -> failwith "idle missing");

  (* --- asset unchecked categories --- *)
  let dir = Filename.temp_file "audit8" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok (Sqlite_store.upsert_project store ~id:"proj8" ~worktree:dir ());
  let location workspace_id =
    {
      Sqlite_store.project_id = "proj8";
      directory = dir;
      slug = "s8";
      version = "2.5.1";
      workspace_id;
      path = None;
    }
  in
  (* local session naming a missing file: checked, not unchecked *)
  let local =
    get_ok
      (Sqlite_store.create_session store ~title:"l"
         ~location:(location None) ())
  in
  let local_id = Session.id local in
  let media = Filename.concat dir "pic.png" in
  let oc = open_out_bin media in
  output_string oc "png";
  close_out oc;
  let synthetic () =
    Message.synthetic
      ~metadata:
        [
          ("source", Message.String "generate_image");
          ("state", Message.String "completed");
        ]
      ("Image request finished. Saved image: " ^ media ^ " (test/image).")
  in
  ignore
    (get_ok (Sqlite_store.append_message store local_id (synthetic ())));
  assert_true "local checked file not unchecked"
    (Sqlite_store.session_unchecked_message_ids store local_id = []);
  assert_true "local environment ready"
    (Sqlite_store.session_environment_ready store local_id);
  (* workspace session: cold sandbox, candidate files unchecked *)
  let ws =
    get_ok
      (Sqlite_store.create_session store ~title:"w"
         ~location:(location (Some "ws_1")) ())
  in
  let ws_id = Session.id ws in
  let ws_msg = synthetic () in
  ignore (get_ok (Sqlite_store.append_message store ws_id ws_msg));
  assert_true "workspace cold unchecked"
    (List.mem (Message.id ws_msg)
       (Sqlite_store.session_unchecked_message_ids store ws_id));
  assert_true "workspace environment cold"
    (not (Sqlite_store.session_environment_ready store ws_id));
  (* corrupt message: checked (shows nothing), not unchecked *)
  ignore
    (get_ok
       (Sqlite_store.exec store
          (Printf.sprintf
             "INSERT INTO session_message (id, session_id, type, seq, \
              time_created, time_updated, data) VALUES ('msg_bad', '%s', \
              'assistant', 99, 1, 1, 'not json');"
             local_id)));
  assert_true "corrupt message checked"
    (not
       (List.mem "msg_bad"
          (Sqlite_store.session_unchecked_message_ids store local_id)));

  (* --- web brotli variants (web-ui.ts serveUI) --- *)
  Http_server.register_web_assets
    ~files:
      [
        ("index.html", "<html>shell</html>");
        ("app.js", "console.log(1)");
      ]
    ~brotli:[ ("app.js", "BRBYTES"); ("index.html", "BRHTML") ];
  let req method_ path headers : Http_server.request =
    { method_; path; query = []; headers; body = "" }
  in
  let handler _ _ _ = None in
  let encoded =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/app.js" [ ("accept-encoding", "gzip, br") ])
  in
  assert_true "brotli body" (encoded.body = "BRBYTES");
  assert_true "brotli content-encoding"
    (List.assoc_opt "content-encoding" encoded.headers = Some "br");
  assert_true "brotli vary"
    (List.assoc_opt "vary" encoded.headers = Some "accept-encoding");
  assert_true "brotli etag suffix"
    (contains (List.assoc "etag" encoded.headers) "-br\"");
  assert_true "brotli content-type"
    (List.assoc_opt "content-type" encoded.headers
    = Some "text/javascript");
  let raw =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/app.js" [ ("accept-encoding", "gzip") ])
  in
  assert_true "raw body without br" (raw.body = "console.log(1)");
  assert_true "raw no content-encoding"
    (List.assoc_opt "content-encoding" raw.headers = None);
  assert_true "raw still vary"
    (List.assoc_opt "vary" raw.headers = Some "accept-encoding");
  assert_true "raw etag differs"
    (List.assoc "etag" raw.headers <> List.assoc "etag" encoded.headers);
  let q0 =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/app.js" [ ("accept-encoding", "br;q=0") ])
  in
  assert_true "br q0 raw" (q0.body = "console.log(1)");
  (* HTML stays decoded even when a brotli variant exists *)
  let shell =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/" [ ("accept-encoding", "br") ])
  in
  assert_true "html never brotli" (shell.body = "<html>shell</html>");
  assert_true "html no accept-encoding vary"
    (List.assoc_opt "vary" shell.headers <> Some "accept-encoding");
  (* 304 on the brotli etag *)
  let cached =
    Http_server.handle ~password:"secret" ~handler
      (req "GET" "/app.js"
         [
           ("accept-encoding", "br");
           ("if-none-match", List.assoc "etag" encoded.headers);
         ])
  in
  assert_true "brotli 304" (cached.status = 304 && cached.body = "");
  Http_server.register_web_assets ~files:[] ~brotli:[];
  print_endline "test_audit8 ok"
