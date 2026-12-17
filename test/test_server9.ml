open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let request path =
  {
    Http_server.method_ = "GET";
    path;
    query = [];
    headers = [];
    body = "";
  }

let () =
  (* --- /doc web shell (fallback HTML snapshot) --- *)
  (match Openapi.web_shell_text () with
   | None -> failwith "web shell missing (gzip?)"
   | Some text ->
       assert_true "shell length"
         (String.length text = Web_shell_snapshot.raw_length);
       assert_true "shell title" (contains text "<title data-sm>OpenCode</title>");
       assert_true "shell assets" (contains text "/_assets/"));
  let response =
    Http_server.handle ~handler:(fun _ _ _ -> None) (request "/doc")
  in
  assert_true "doc status" (response.Http_server.status = 200);
  assert_true "doc shell body"
    (String.length response.Http_server.body
     = Web_shell_snapshot.raw_length);

  (* --- asset follow incremental + stats SQL --- *)
  let dir = Filename.temp_file "server9" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let png = Filename.concat dir "pic.png" in
  let channel = open_out_bin png in
  output_string channel "png-bytes";
  close_out channel;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok (Sqlite_store.upsert_project store ~id:"proj9" ~worktree:dir ());
  let location =
    {
      Sqlite_store.project_id = "proj9";
      directory = dir;
      slug = "s9";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let session =
    get_ok (Sqlite_store.create_session store ~title:"a" ~location ())
  in
  let session_id = Session.id session in
  let insert_message seq =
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
  insert_message 0;
  let diff = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "follow first added" (List.length diff.Sqlite_store.added = 1);
  assert_true "follow watermark"
    (Sqlite_store.asset_follow_watermark store session_id = Some (0, 1));
  insert_message 1;
  let diff2 = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "follow incremental added"
    (List.length diff2.Sqlite_store.added = 1
    && diff2.Sqlite_store.removed = []);
  assert_true "follow watermark advanced"
    (Sqlite_store.asset_follow_watermark store session_id = Some (1, 2));
  let rows = get_ok (Sqlite_store.list_session_assets store session_id) in
  assert_true "follow rows" (List.length rows = 2);
  let diff3 = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "follow idempotent"
    (diff3.Sqlite_store.added = [] && diff3.Sqlite_store.removed = []);

  (* stats SQL aggregation over compaction usage events *)
  let usage cost input =
    Json.Object
      [
        ("source", Json.String "compaction");
        ("cost", Json.Number (string_of_float cost));
        ( "tokens",
          Json.Object
            [
              ("input", Json.Number (string_of_float input));
              ("output", Json.Number "10");
              ("reasoning", Json.Number "5");
              ( "cache",
                Json.Object
                  [ ("read", Json.Number "3"); ("write", Json.Number "2") ] );
            ] );
      ]
  in
  ignore
    (get_ok
       (Sqlite_store.event_append store ~aggregate_id:session_id
          ~type_:"session.usage.recorded" ~data:(usage 1.5 100.)));
  ignore
    (get_ok
       (Sqlite_store.event_append store ~aggregate_id:session_id
          ~type_:"session.usage.recorded" ~data:(usage 2.5 (-20.))));
  ignore
    (get_ok
       (Sqlite_store.event_append store ~aggregate_id:"ses_other"
          ~type_:"session.usage.recorded" ~data:(usage 99. 999.)));
  let now = int_of_float (Unix.gettimeofday () *. 1000.) in
  (match
     Sqlite_store.stats_compaction_usage store ~session_ids:[ session_id ]
       ~from_ms:0 ~to_ms:(now + 1000)
   with
   | None -> failwith "stats sql missing"
   | Some aggregate ->
       assert_true "stats sql input clamp"
         (aggregate.Sqlite_store.usage_input = 100.);
       assert_true "stats sql output"
         (aggregate.Sqlite_store.usage_output = 20.);
       assert_true "stats sql cost" (aggregate.Sqlite_store.usage_cost = 4.));
  Sqlite_store.close store;

  (* --- handler-level per-directory automations gate --- *)
  let state = Server_gap.make_state () in
  Server_gap.set_automation_directory_config state (fun directory ->
      if directory = "/off" then Some false
      else if directory = "/on" then Some true
      else None);
  let create_request directory =
    {
      Http_server.method_ = "POST";
      path = "/api/experimental/automation";
      query = [];
      headers = [];
      body =
        Json.to_string
          (Json.Object
             [
               ("name", Json.String "a");
               ("directory", Json.String directory);
               ("trigger", Json.Object [ ("type", Json.String "manual") ]);
               ("action", Json.Object [ ("type", Json.String "prompt") ]);
             ]);
    }
  in
  (match
     Server_gap.automation_handler state (create_request "/off")
       "experimental.automation.create" []
   with
   | Some response ->
       assert_true "handler gate off 403" (response.Http_server.status = 403)
   | None -> failwith "handler gate off missing");
  (match
     Server_gap.automation_handler state (create_request "/on")
       "experimental.automation.create" []
   with
   | Some response ->
       assert_true "handler gate on not 403"
         (response.Http_server.status <> 403)
   | None -> failwith "handler gate on missing");
  print_endline "test_server9 ok"
