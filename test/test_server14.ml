open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub haystack i m = needle || go (i + 1))
  in
  m = 0 || go 0

let drain sub =
  let rec go acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> go (frame :: acc)
    | _ -> List.rev acc
  in
  go []

let types_of frames =
  List.filter_map
    (fun frame ->
      match
        Json.parse
          (String.trim (String.sub frame 5 (String.length frame - 5)))
      with
      | Ok json -> (
          match Json.find "type" json with
          | Some (Json.String type_) -> Some type_
          | _ -> None)
      | Error _ -> None)
    frames

let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let model : Message.model_ref =
  { id = "m1"; providerID = "p1"; variant = None }

let usage ?cost_usd ?cost_source () : Turn.usage =
  {
    Turn.empty_usage with
    contextTokens = Some 300000.;
    nonCachedInputTokens = Some 100000.;
    cacheReadInputTokens = Some 50000.;
    cacheWriteInputTokens = Some 10000.;
    outputTokens = Some 10000.;
    reasoningTokens = Some 2000.;
    cost_usd;
    cost_source;
  }

let finish usage =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      usage = Some usage;
      native = None;
    }

let text id body =
  [
    Turn.Text_start { id; native = None };
    Turn.Text_delta { id; text = body; native = None };
    Turn.Text_end { id; text = None; native = None };
  ]

let () =
  (* --- turn publisher: cost/snapshot/credentialID/inbox.delivered --- *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  let snapshots = ref [ "snap-start"; "snap-end" ] in
  let capture () =
    match !snapshots with
    | head :: rest ->
        snapshots := rest;
        Some head
    | [] -> Some "snap-end"
  in
  let diff_from = ref "" and diff_to = ref "" in
  let costs : Session_usage.cost list =
    [
      {
        tier_context_size = None;
        input = 2.;
        output = 10.;
        cache_read = 0.5;
        cache_write = 3.;
      };
      {
        tier_context_size = Some 200000.;
        input = 4.;
        output = 20.;
        cache_read = 1.;
        cache_write = 6.;
      };
    ]
  in
  let publisher =
    Server_events.turn_publisher producer ~session_id:"ses_1"
      ~agent:"build" ~model ~assistant_message_id:"msg_1"
      ~credential_id:"cred_1" ~costs ~capture_snapshot:capture
      ~snapshot_files:(fun ~from ~to_ ->
        diff_from := from;
        diff_to := to_;
        Some [ "a.txt"; "b.txt" ])
      ()
  in
  Server_events.turn_begin publisher ~inbox_ids:[ "in_1"; "in_2" ] ();
  List.iter (Server_events.turn_publish_event publisher) (text "t1" "hi");
  Server_events.turn_publish_event publisher (finish (usage ()));
  Server_events.turn_finish publisher ~outcome:(Ok ());
  let frames = drain sub in
  let types = types_of frames in
  assert_true "inbox delivered order"
    (match types with
     | "session.execution.started" :: "session.status"
       :: "session.inbox.delivered" :: "session.inbox.delivered"
       :: "session.step.started" :: _ ->
         true
     | _ -> false);
  let all = String.concat "" frames in
  assert_true "delivered ids"
    (contains all "\"inboxID\":\"in_1\""
    && contains all "\"inboxID\":\"in_2\"");
  assert_true "credentialID on step started"
    (contains all "\"credentialID\":\"cred_1\"");
  assert_true "start snapshot on step started"
    (contains all "\"snapshot\":\"snap-start\"");
  assert_true "end snapshot on step ended"
    (contains all "\"snapshot\":\"snap-end\"");
  assert_true "snapshot files diff"
    (contains all "\"files\":[\"a.txt\",\"b.txt\"]"
    && !diff_from = "snap-start" && !diff_to = "snap-end");
  (* tier pricing (context 300K > 200K tier) on billed tokens:
     (100K*4 + 10K*20 + 50K*1 + 10K*6) / 1M = 0.71 *)
  assert_true "tier catalog cost" (contains all "\"cost\":0.71");
  (* stored tokens are context-sized: input absorbs the gap *)
  assert_true "context-sized input" (contains all "\"input\":240000");

  (* provider-reported zero cost is authoritative *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  let publisher =
    Server_events.turn_publisher producer ~session_id:"ses_2"
      ~agent:"build" ~model ~assistant_message_id:"msg_2" ~costs
      ~capture_snapshot:(fun () -> Some "same")
      ~snapshot_files:(fun ~from:_ ~to_:_ -> Some [ "never" ])
      ()
  in
  Server_events.turn_begin publisher ();
  List.iter (Server_events.turn_publish_event publisher) (text "t1" "hi");
  Server_events.turn_publish_event publisher
    (finish (usage ~cost_usd:0. ~cost_source:"provider" ()));
  Server_events.turn_finish publisher ~outcome:(Ok ());
  let all = String.concat "" (drain sub) in
  assert_true "provider zero cost wins" (contains all "\"cost\":0");
  assert_true "unchanged snapshot files empty"
    (contains all "\"files\":[]");

  (* failure without a finish omits cost/tokens *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  let publisher =
    Server_events.turn_publisher producer ~session_id:"ses_3"
      ~agent:"build" ~model ~assistant_message_id:"msg_3" ~costs ()
  in
  Server_events.turn_begin publisher ();
  List.iter (Server_events.turn_publish_event publisher) (text "t1" "hi");
  Server_events.turn_finish publisher
    ~outcome:
      (Error
         {
           Message.type_ = "provider.error";
           message = "boom";
           status = None;
           retryAfterMs = None;
         });
  let frames = drain sub in
  let failed =
    List.find_opt (fun frame -> contains frame "session.step.failed") frames
  in
  (match failed with
   | Some frame ->
       assert_true "failed omits cost" (not (contains frame "\"cost\""));
       assert_true "failed omits tokens" (not (contains frame "\"tokens\""))
   | None -> failwith "step.failed missing");

  (* --- retry: pre-output same assistant, fresh after output --- *)
  let bus = Server_sse.create_bus () in
  let producer = Server_events.create bus in
  let sub = Server_sse.subscribe bus () in
  let publisher =
    Server_events.turn_publisher producer ~session_id:"ses_4"
      ~agent:"build" ~model ~assistant_message_id:"msg_4" ~costs ()
  in
  Server_events.turn_begin publisher ();
  let before = Message.now_ms () in
  Server_events.turn_retry_scheduled publisher ~attempt:2 ~delay_ms:5000
    ~error:
      {
        Message.type_ = "provider.rate-limit";
        message = "slow down";
        status = Some 429;
        retryAfterMs = Some 5000;
      }
    ~fresh_assistant:false;
  assert_true "retry keeps assistant"
    (Server_events.turn_assistant_message_id publisher = "msg_4");
  let frames = drain sub in
  assert_true "retry sequence"
    (types_of frames
    = [
        "session.execution.started";
        "session.status";
        "session.step.started";
        "session.retry.scheduled";
      ]);
  let all = String.concat "" frames in
  assert_true "retry attempt" (contains all "\"attempt\":2");
  assert_true "retry names assistant"
    (contains all "\"assistantMessageID\":\"msg_4\"");
  (* at = now + delay *)
  let at =
    List.find_map
      (fun frame ->
        match
          Json.parse
            (String.trim (String.sub frame 5 (String.length frame - 5)))
        with
        | Ok json -> (
            match Json.find "data" json with
            | Some data -> (
                match Json.find "at" data with
                | Some (Json.Number at) -> Int64.of_string_opt at
                | _ -> None)
            | None -> None)
        | Error _ -> None)
      frames
  in
  (match at with
   | Some at ->
       assert_true "retry at now+delay"
         (at >= Int64.add before 5000L
         && at <= Int64.add (Message.now_ms ()) 5000L)
   | None -> failwith "retry at missing");
  (* output, then a fresh-assistant retry settles the step *)
  List.iter (Server_events.turn_publish_event publisher) (text "t1" "hi");
  Server_events.turn_publish_event publisher (finish (usage ()));
  Server_events.turn_retry_scheduled publisher ~attempt:3 ~delay_ms:100
    ~error:
      {
        Message.type_ = "provider.error";
        message = "boom";
        status = None;
        retryAfterMs = None;
      }
    ~fresh_assistant:true;
  let rotated = Server_events.turn_assistant_message_id publisher in
  assert_true "fresh retry rotates" (rotated <> "msg_4");
  let frames = drain sub in
  let types = types_of frames in
  assert_true "fresh retry settles then schedules"
    (let rec go = function
       | "session.step.failed" :: "session.retry.scheduled" :: _ -> true
       | _ :: rest -> go rest
       | [] -> false
     in
     go types);
  let all = String.concat "" frames in
  assert_true "fresh retry schedule names settled assistant"
    (contains all "\"assistantMessageID\":\"msg_4\"");
  assert_true "failed step carries recorded cost"
    (contains all "\"cost\":0.71");
  List.iter (Server_events.turn_publish_event publisher) (text "t2" "done");
  Server_events.turn_publish_event publisher (finish (usage ()));
  Server_events.turn_finish publisher ~outcome:(Ok ());
  ignore (drain sub);

  (* --- admission hooks: enqueued before wake, resume=false queued --- *)
  let store = Session_store.create_store () in
  let log = ref [] in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1"
      ~on_inbox_enqueued:(fun ~session_id ~inbox_id ~item:_ ~location:_ ->
        log := ("enqueued:" ^ session_id ^ ":" ^ inbox_id) :: !log)
      ~prompt_wake_inbox:(fun ~session_id ~inbox_id ->
        log := ("wake:" ^ session_id ^ ":" ^ inbox_id) :: !log)
      store
  in
  let call method_ path ?(body = "") () =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
             method_ path (String.length body) body)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  ignore (call "POST" "/api/session" ~body:{|{"id":"ses_1"}|} ());
  let response =
    call "POST" "/api/session/ses_1/prompt"
      ~body:{|{"id":"msg_p1","text":"hi"}|} ()
  in
  assert_true "prompt admitted" (response.status = 200);
  assert_true "enqueued before wake"
    (List.rev !log = [ "enqueued:ses_1:msg_p1"; "wake:ses_1:msg_p1" ]);
  log := [];
  let response =
    call "POST" "/api/session/ses_1/prompt"
      ~body:{|{"id":"msg_p2","text":"later","resume":false}|} ()
  in
  assert_true "queued prompt admitted" (response.status = 200);
  assert_true "resume=false enqueued without wake"
    (List.rev !log = [ "enqueued:ses_1:msg_p2" ]);
  log := [];
  let response =
    call "POST" "/api/session/ses_1/synthetic"
      ~body:{|{"id":"syn_1","text":"note"}|} ()
  in
  assert_true "synthetic admitted" (response.status = 200);
  assert_true "synthetic enqueued before wake"
    (List.rev !log = [ "enqueued:ses_1:syn_1"; "wake:ses_1:syn_1" ]);

  (* --- artifact server route: receipt round trip --- *)
  let calls = ref [] in
  let receipt_json version =
    Json.Object [ ("v", Json.Number (string_of_int version)) ]
  in
  let receipt_version = function
    | Some json -> (
        match Json.find "v" json with
        | Some (Json.Number value) -> value
        | _ -> "?")
    | None -> "none"
  in
  let provider : Artifact_provider.provider =
    {
      id = "cloud";
      name = "Cloud";
      capabilities = [ "static"; "spa"; "server-code" ];
      audiences = [ "private"; "public" ];
      default_audience = "private";
      prompt = "cloud prompt";
      destination =
        (fun target ->
          calls :=
            ("destination:" ^ target.title ^ ":"
           ^ receipt_version target.receipt)
            :: !calls;
          Ok "cloud:ws1");
      create =
        (fun input ->
          calls :=
            ("create:" ^ receipt_version input.receipt ^ ":"
           ^ input.visibility ^ ":"
            ^ String.concat ","
                (List.map fst input.server_files))
            :: !calls;
          Ok
            {
              Artifact_provider.url =
                Some ("https://cloud.example/" ^ input.id);
              receipt = Some (receipt_json 1);
            });
      update =
        (fun _id input ->
          calls :=
            ("update:" ^ receipt_version input.receipt ^ ":"
           ^ input.visibility)
            :: !calls;
          (* url omitted keeps the existing one *)
          Ok
            { Artifact_provider.url = None; receipt = Some (receipt_json 2) });
      read =
        (fun _id receipt ->
          calls := ("read:" ^ receipt_version receipt) :: !calls;
          Ok [ ("index.html", "<h1>live</h1>") ]);
      delete =
        (fun _id receipt ->
          calls := ("delete:" ^ receipt_version receipt) :: !calls;
          Ok ());
    }
  in
  let registry = Artifact_provider.create_registry () in
  Artifact_provider.add registry provider;
  Artifact_provider.set_default registry "cloud";
  Artifact_provider.active := registry;
  let dir = Filename.temp_file "server14art" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("artifacts", Json.Bool true) ]);
  let call method_ path ?(body = "") () =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
             method_ path (String.length body) body)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_gap.handler state) request
  in
  let data_of response =
    match Json.parse response.Http_server.body with
    | Ok json -> (
        match Json.find "data" json with
        | Some data -> data
        | None -> failwith ("missing data: " ^ response.body))
    | Error e -> failwith (Json.error_to_string e)
  in
  let str_field name json =
    match Json.find name json with
    | Some (Json.String value) -> Some value
    | _ -> None
  in
  let bundle_body visibility =
    Json.to_string
      (Json.Object
         ([
            ("title", Json.String "Site");
            ( "files",
              Json.Object
                [
                  ( "artifact.json",
                    Json.String
                      {|{"assets":"dist","spa":true,"server":"server.js"}|} );
                  ("dist/index.html", Json.String "<h1>v1</h1>");
                  ("server.js", Json.String "export default {}");
                ] );
          ]
         @
         match visibility with
         | Some visibility -> [ ("visibility", Json.String visibility) ]
         | None -> []))
  in
  let response =
    call "POST" "/api/experimental/artifacts" ~body:(bundle_body None) ()
  in
  assert_true "artifact create 200" (response.status = 200);
  let info = data_of response in
  let artifact_id = Option.value (str_field "id" info) ~default:"" in
  if
    List.rev !calls
    <> [ "destination:Site:none"; "create:none:private:server.js" ]
  then
    failwith ("create calls: " ^ String.concat " | " (List.rev !calls));
  calls := [];
  let response =
    call "PATCH"
      ("/api/experimental/artifacts/" ^ artifact_id)
      ~body:(bundle_body (Some "public")) ()
  in
  assert_true "artifact update 200" (response.status = 200);
  assert_true "update keeps url when omitted"
    (contains
       (Option.value (str_field "url" (data_of response)) ~default:"")
       "cloud.example");
  assert_true "update receipt + existing visibility"
    (List.mem "update:1:private" !calls);
  calls := [];
  let response =
    call "GET" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_true "artifact get 200" (response.status = 200);
  assert_true "read gets updated receipt" (List.mem "read:2" !calls);
  calls := [];
  let response =
    call "DELETE" ("/api/experimental/artifacts/" ^ artifact_id) ()
  in
  assert_true "artifact delete 204" (response.status = 204);
  assert_true "delete gets receipt" (List.mem "delete:2" !calls);
  Artifact_provider.active := Artifact_provider.create_registry ();

  (* --- artifact tool: authorize after destination, receipt saved --- *)
  let tmp =
    Filename.concat (Filename.get_temp_dir_name ())
      ("server14-" ^ string_of_int (Unix.getpid ()))
  in
  (try Unix.mkdir tmp 0o755 with _ -> ());
  let db =
    get_ok (Sqlite_store.open_store (Filename.concat tmp "kv.db"))
  in
  Tool_namespace_wire.artifact_record_db := Some db;
  let store = Session_store.create_store () in
  let caller =
    get_ok
      (Session_store.create store ~projectID:"proj" ~agent:"build"
         ~title:"Caller"
         ~location:{ directory = tmp; workspaceID = None } ())
  in
  let order = ref [] in
  let update_receipt = ref (Some (receipt_json 2)) in
  let tool_provider : Artifact_provider.provider =
    {
      id = "cloud";
      name = "Cloud";
      capabilities = [ "static" ];
      audiences = [ "private" ];
      default_audience = "private";
      prompt = "cloud prompt";
      destination =
        (fun target ->
          order :=
            ("destination:" ^ receipt_version target.receipt) :: !order;
          Ok "cloud:ws1");
      create =
        (fun input ->
          order := ("create:" ^ receipt_version input.receipt) :: !order;
          Ok
            {
              Artifact_provider.url =
                Some ("https://cloud.example/" ^ input.id);
              receipt = Some (receipt_json 1);
            });
      update =
        (fun _id input ->
          order := ("update:" ^ receipt_version input.receipt) :: !order;
          Ok
            {
              Artifact_provider.url = None;
              receipt = !update_receipt;
            });
      read = (fun _id _receipt -> Ok [ ("index.html", "<h1>hi</h1>") ]);
      delete = (fun _id _receipt -> Ok ());
    }
  in
  let providers = Artifact_provider.create_registry () in
  Artifact_provider.add providers tool_provider;
  Artifact_provider.set_default providers "cloud";
  Tool_namespace_wire.artifact_providers := providers;
  let env : Tool_namespace_wire.env =
    {
      session_id = caller.Session.id;
      store;
      deep = Session_deep.make_state ();
      agents = Agent.registry_of (Agent.builtins ~home:tmp ());
      catalog = [];
      project_id = "proj";
      directory = tmp;
      home = tmp;
      gates = Tool_namespace.all_gates;
      persist = (fun _ -> ());
      deliver_prompt =
        (fun ~session_id:_ ~text:_ ~delivery:_ ~origin:_ -> ());
      interrupt_session = (fun _ -> ());
      worktree =
        (fun () ->
          ( {
              Worktree.store = Worktree.store_create ();
              local = true;
              load_settings =
                (fun _ ->
                  Ok
                    (Worktree.default_settings ~data_dir:tmp
                       ~project_id:"proj"));
              on_updated = (fun _ -> ());
            },
            { Worktree.id = "proj"; worktree = tmp; start_command = None }
          ));
      server_state =
        Server_gap.make_state ~directory:tmp ~project_id:"proj" ();
      mcp =
        (fun () ->
          Mcp_wiring.of_config ~directory:tmp ~version:"test"
            ~credentials:(Credential.create_store ()) Config.empty);
    }
  in
  let obj fields = Message.Object fields in
  let str value = Message.String value in
  let create_input =
    obj
      [
        ("title", str "Demo");
        ("files", obj [ ("index.html", str "<h1>hi</h1>") ]);
      ]
  in
  Permission.publish_authorizer :=
    Some
      (fun _target ->
        order := "authorize" :: !order;
        Error "rejected by test");
  (match
     Tool_namespace_wire.handler env "opencode.artifact_create" create_input
   with
   | Error "rejected by test" -> ()
   | _ -> failwith "rejected publish must fail");
  assert_true "authorize after destination, before create"
    (List.rev !order = [ "destination:none"; "authorize" ]);
  order := [];
  Permission.publish_authorizer :=
    Some
      (fun _target ->
        order := "authorize" :: !order;
        Ok ());
  let created_id =
    match
      Tool_namespace_wire.handler env "opencode.artifact_create" create_input
    with
    | Ok (_, Some (Message.Object fields), _) -> (
        match List.assoc_opt "id" fields with
        | Some (Message.String id) -> id
        | _ -> failwith "created id")
    | _ -> failwith "create"
  in
  assert_true "create order"
    (List.rev !order = [ "destination:none"; "authorize"; "create:none" ]);
  (match Tool_namespace_wire.artifact_record_load created_id with
   | Some record ->
       assert_true "receipt saved" (record.receipt = Some (receipt_json 1))
   | None -> failwith "record missing");
  order := [];
  let update_input =
    obj
      [
        ("id", str created_id);
        ("files", obj [ ("index.html", str "<h1>v2</h1>") ]);
      ]
  in
  (match
     Tool_namespace_wire.handler env "opencode.artifact_update" update_input
   with
   | Ok _ -> ()
   | Error message -> failwith ("update: " ^ message));
  assert_true "update gets receipt"
    (List.mem "update:1" !order);
  (match Tool_namespace_wire.artifact_record_load created_id with
   | Some record ->
       assert_true "receipt replaced"
         (record.receipt = Some (receipt_json 2))
   | None -> failwith "record missing after update");
  update_receipt := None;
  (match
     Tool_namespace_wire.handler env "opencode.artifact_update" update_input
   with
   | Ok _ -> ()
   | Error message -> failwith ("update2: " ^ message));
  (match Tool_namespace_wire.artifact_record_load created_id with
   | Some record ->
       assert_true "omitted receipt keeps existing"
         (record.receipt = Some (receipt_json 2))
   | None -> failwith "record missing after update2");
  Permission.publish_authorizer := None;

  (* --- asset CHECK_TIMEOUT: slow/failed checks are unchecked --- *)
  assert_true "check timeout is 10s"
    (Sqlite_store.asset_check_timeout_ms = 10_000);
  let slow _candidate =
    Thread.delay 0.5;
    `Found ("slow.png", 1)
  in
  let started = Unix.gettimeofday () in
  let found =
    Sqlite_store.find_asset_file_with ~check:slow ~timeout_ms:50
      [ "slow.png" ]
  in
  assert_true "timeout is unchecked"
    (found = Sqlite_store.Asset_unchecked);
  assert_true "timeout bounds the wait"
    (Unix.gettimeofday () -. started < 0.4);
  let failed _candidate = `Failed in
  assert_true "failed check is unchecked"
    (Sqlite_store.find_asset_file_with ~check:failed ~timeout_ms:1000
       [ "x.png" ]
    = Sqlite_store.Asset_unchecked);
  let absent_then_found = function
    | "a.png" -> `Absent
    | path -> `Found (path, 3)
  in
  assert_true "absent tries next candidate"
    (Sqlite_store.find_asset_file_with ~check:absent_then_found
       ~timeout_ms:1000 [ "a.png"; "b.png" ]
    = Sqlite_store.Asset_found ("b.png", 3));
  assert_true "all absent is absent"
    (Sqlite_store.find_asset_file_with
       ~check:(fun _ -> `Absent)
       ~timeout_ms:1000 [ "a.png" ]
    = Sqlite_store.Asset_absent);

  (* unchecked reindex preserves the existing path row *)
  let dir = Filename.temp_file "server14asset" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let png = Filename.concat dir "pic.png" in
  let channel = open_out_bin png in
  output_string channel "png-bytes";
  close_out channel;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok (Sqlite_store.upsert_project store ~id:"proj14" ~worktree:dir ());
  let location =
    {
      Sqlite_store.project_id = "proj14";
      directory = dir;
      slug = "s14";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let session =
    get_ok (Sqlite_store.create_session store ~title:"a" ~location ())
  in
  let session_id = Session.id session in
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
              'synthetic', 0, 1, 1, '%s');"
             (Message.id message) session_id
             (String.concat "''"
                (String.split_on_char '\''
                   (Message_json.json_to_string
                      (Message_json.to_json message)))))));
  let diff = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "asset first added" (List.length diff.added = 1);
  let rows = get_ok (Sqlite_store.list_session_assets store session_id) in
  assert_true "asset path row"
    (match rows with
     | [ row ] -> row.Sqlite_store.asset_path = Some png
     | _ -> false);
  (* the environment goes cold: checks are unchecked now, and the
     follow reindex must keep the path row instead of dropping it *)
  ignore
    (get_ok
       (Sqlite_store.exec store
          (Printf.sprintf
             "UPDATE session_v2 SET workspace_id = 'ws1' WHERE id = '%s';"
             session_id)));
  assert_true "cold environment unchecked"
    (Sqlite_store.session_unchecked_message_ids store session_id
    = [ Message.id message ]);
  let diff = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "unchecked reindex removes nothing" (diff.removed = []);
  let rows = get_ok (Sqlite_store.list_session_assets store session_id) in
  assert_true "path row preserved while unchecked"
    (match rows with
     | [ row ] -> row.Sqlite_store.asset_path = Some png
     | _ -> false);
  print_endline "test_server14 ok"
