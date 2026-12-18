open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let call state method_ path ?body () =
  Http_server.handle ~handler:(Server_gap.handler state)
    (request_of method_ path ?body ())

let json_of response =
  match Json.parse response.Http_server.body with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let string_field name json =
  match Json.find name json with Some (Json.String s) -> s | _ -> ""

let data_of response =
  match Json.find "data" (json_of response) with
  | Some data -> data
  | None -> failwith "missing data envelope"

let temp_dir () =
  let dir = Filename.temp_file "server3" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let () =
  let dir = temp_dir () in
  (* --- oauth/command real flow: command method spawns, stderr is
     the pending message, stdout becomes the key credential --- *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.seed state "integration"
    [
      Json.Object
        [
          ("id", Json.String "demo");
          ("name", Json.String "Demo");
          ( "methods",
            Json.Array
              [
                Json.Object
                  [
                    ("type", Json.String "command");
                    ("id", Json.String "login");
                    ("label", Json.String "login");
                    ( "command",
                      Json.Array
                        [
                          Json.String "/bin/sh";
                          Json.String "-c";
                          Json.String
                            "echo waiting >&2; echo demo-key-123";
                        ] );
                  ];
                Json.Object
                  [
                    ("type", Json.String "command");
                    ("id", Json.String "fail");
                    ("label", Json.String "fail");
                    ( "command",
                      Json.Array
                        [
                          Json.String "/bin/sh";
                          Json.String "-c";
                          Json.String "echo nope >&2; exit 3";
                        ] );
                  ];
              ] );
          ("connections", Json.Array []);
        ];
    ];
  let response =
    call state "POST" "/api/integration/demo/connect/command"
      ~body:"{\"methodID\":\"login\"}" ()
  in
  assert_eq "command connect 200" "200" (string_of_int response.status);
  let attempt_id = string_field "attemptID" (data_of response) in
  assert_true "command attempt id" (attempt_id <> "");
  let rec poll_command tries =
    let response =
      call state "GET"
        ("/api/integration/demo/connect/command/" ^ attempt_id)
        ()
    in
    let status = string_field "status" (data_of response) in
    if status = "pending" && tries > 0 then begin
      Unix.sleepf 0.05;
      poll_command (tries - 1)
    end
    else status
  in
  assert_eq "command completes" "complete" (poll_command 40);
  let credentials = !(Server_gap.collection state "credential") in
  assert_true "command credential stored"
    (List.exists
       (fun item ->
         string_field "integrationID" item = "demo"
         &&
         match Json.find "value" item with
         | Some value -> string_field "key" value = "demo-key-123"
         | None -> false)
       credentials);
  (* failing command: failed status carries stderr *)
  let response =
    call state "POST" "/api/integration/demo/connect/command"
      ~body:"{\"methodID\":\"fail\"}" ()
  in
  let attempt_id = string_field "attemptID" (data_of response) in
  let rec poll_failed tries =
    let response =
      call state "GET"
        ("/api/integration/demo/connect/command/" ^ attempt_id)
        ()
    in
    let data = data_of response in
    if string_field "status" data = "pending" && tries > 0 then begin
      Unix.sleepf 0.05;
      poll_failed (tries - 1)
    end
    else data
  in
  let data = poll_failed 40 in
  assert_eq "command failed" "failed" (string_field "status" data);
  assert_eq "command failed message" "nope" (string_field "message" data);
  (* unknown oauth method: authorization error, not a stub attempt *)
  let response =
    call state "POST" "/api/integration/demo/connect/oauth"
      ~body:"{\"methodID\":\"oauth\"}" ()
  in
  assert_true "oauth unknown method rejected" (response.status >= 400);
  (* unknown command method *)
  let response =
    call state "POST" "/api/integration/demo/connect/command"
      ~body:"{\"methodID\":\"missing\"}" ()
  in
  assert_eq "command method 404" "IntegrationMethodNotFoundError"
    (string_field "_tag" (json_of response));

  (* --- automation real execution: shell + code --- *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  let create action =
    let response =
      call state "POST" "/api/experimental/automation"
        ~body:
          ("{\"name\":\"job\",\"directory\":\"" ^ dir
         ^ "\",\"trigger\":{\"type\":\"every\",\"every\":\"1h\"},\"action\":"
         ^ action ^ "}")
        ()
    in
    assert_eq "automation create" "200" (string_of_int response.status);
    string_field "id" (data_of response)
  in
  let run id =
    let response =
      call state "POST" ("/api/experimental/automation/" ^ id ^ "/run") ()
    in
    assert_eq "automation run 200" "200" (string_of_int response.status);
    data_of response
  in
  let id = create "{\"type\":\"shell\",\"command\":\"echo hello-shell\"}" in
  let data = run id in
  assert_eq "shell outcome" "fired" (string_field "lastOutcome" data);
  assert_true "shell output"
    (let output = string_field "lastOutput" data in
     String.length output > 13
     && String.sub output 0 13 = "Exit code: 0\n");
  let id = create "{\"type\":\"shell\",\"command\":\"exit 2\"}" in
  let data = run id in
  assert_eq "shell failed outcome" "failed"
    (string_field "lastOutcome" data);
  let id =
    create
      "{\"type\":\"code\",\"code\":\"return { state: { n: (input.state?.n ?? 0) + 1 } }\"}"
  in
  let data = run id in
  assert_eq "code outcome" "fired" (string_field "lastOutcome" data);
  (match Json.find "state" data with
   | Some state_json ->
       assert_true "code state committed"
         (Json.find "n" state_json = Some (Json.Number "1"))
   | None -> failwith "code state missing");
  let data = run id in
  (match Json.find "state" data with
   | Some state_json ->
       assert_true "code state advances"
         (Json.find "n" state_json = Some (Json.Number "2"))
   | None -> failwith "code state missing 2");
  (* prompt without a registered admission hook fails honestly *)
  let id =
    create
      "{\"type\":\"prompt\",\"prompt\":\"hi\",\"to\":{\"session\":\"ses_x\"}}"
  in
  let data = run id in
  assert_eq "prompt no hook failed" "failed"
    (string_field "lastOutcome" data);

  (* --- push sender: truncation, level, seal, retry, clear --- *)
  let secret =
    Machine_link.base64_encode (String.make 32 'k')
  in
  let posts = ref [] in
  let kv = Hashtbl.create 8 in
  let gone = ref [] in
  let env : Push_sender.env =
    {
      Push_sender.paused = (fun () -> false);
      targets =
        (fun ~session_id:_ ->
          [
            {
              Push_sender.device_id = "dev1";
              callback_url = "https://relay.example/push";
              secret;
              level = "all";
              paused = false;
            };
            {
              Push_sender.device_id = "dev2";
              callback_url = "https://relay.example/push2";
              secret;
              level = "attention";
              paused = false;
            };
            {
              Push_sender.device_id = "dev3";
              callback_url = "https://relay.example/push3";
              secret;
              level = "none";
              paused = false;
            };
          ]);
      device =
        (fun device_id ->
          Some
            {
              Push_sender.device_id;
              callback_url = "https://relay.example/" ^ device_id;
              secret;
              level = "all";
              paused = false;
            });
      kv_get = (fun key -> Hashtbl.find_opt kv key);
      kv_set = (fun key value -> Hashtbl.replace kv key value);
      kv_remove = (fun key -> Hashtbl.remove kv key);
      kv_scan =
        (fun prefix ->
          Hashtbl.fold
            (fun key value acc ->
              if
                String.length key >= String.length prefix
                && String.sub key 0 (String.length prefix) = prefix
              then (key, value) :: acc
              else acc)
            kv []);
      post =
        (fun ~url ~body ->
          posts := (url, body) :: !posts;
          Ok 200);
      remove_gone =
        (fun ~device_id ~callback_url:_ -> gone := device_id :: !gone);
      sleep_ms = (fun _ -> ());
    }
  in
  let notification : Push_sender.notification =
    {
      id = "ses_1";
      type_ = "turn";
      session_id = "ses_1";
      directory = dir;
      time = 1000;
      title = "OpenCode";
      body = String.make 300 'b';
      data =
        Json.Object
          [ ("outcome", Json.String "succeeded");
            ("text", Json.String (String.make 5000 't')) ];
      attention = false;
    }
  in
  let message = Push_sender.message_json notification in
  assert_true "message within 2600" (String.length message <= 2600);
  (match Json.parse message with
   | Ok parsed ->
       assert_true "body capped 200"
         (String.length (string_field "body" parsed) <= 203);
       (match Json.find "data" parsed with
        | Some data ->
            assert_true "text dropped"
              (Json.find "text" data = None);
            assert_true "truncated marked"
              (Json.find "truncated" data = Some (Json.Bool true))
        | None -> failwith "message data")
   | Error _ -> failwith "message json");
  Push_sender.send env notification;
  (* only dev1 (all) gets a non-attention turn; dev2 attention-only,
     dev3 none *)
  assert_eq "one delivery" "1" (string_of_int (List.length !posts));
  assert_true "sent record"
    (Hashtbl.mem kv "push:sent:ses_1");
  (* sealed box opens with the device secret *)
  (match !posts with
   | [ (_url, body) ] -> (
       match Json.parse body with
       | Ok parsed -> (
           match Json.find "box" parsed with
           | Some (Json.String box) -> (
               match Push_crypto.open_sealed ~secret ~id:"dev1" box with
               | Some opened ->
                   assert_eq "sealed roundtrip" message opened
               | None -> failwith "seal open")
           | _ -> failwith "box field")
       | Error _ -> failwith "post json")
   | _ -> failwith "posts shape");
  posts := [];
  Push_sender.clear env ~ids:[ "ses_1" ] ~time:2000;
  assert_eq "clear delivered" "1" (string_of_int (List.length !posts));
  assert_true "sent record removed"
    (not (Hashtbl.mem kv "push:sent:ses_1"));
  (* retry on 5xx then success; 410 removes gone *)
  let attempts = ref 0 in
  let flaky =
    {
      env with
      Push_sender.post =
        (fun ~url:_ ~body:_ ->
          incr attempts;
          if !attempts < 3 then Ok 503 else Ok 200);
    }
  in
  Push_sender.send flaky { notification with id = "ses_2" };
  assert_eq "retried thrice" "3" (string_of_int !attempts);
  let gone_env =
    { env with Push_sender.post = (fun ~url:_ ~body:_ -> Ok 410) }
  in
  Push_sender.send gone_env { notification with id = "ses_3" };
  assert_true "gone removed" (!gone <> []);

  (* --- push watcher: finished turn + permission + clear rules --- *)
  let sent = ref [] in
  let cleared = ref [] in
  let watcher =
    Push_sender.make_watcher
      {
        Push_sender.has_devices = (fun () -> true);
        lookup =
          (fun session_id ->
            Some
              {
                Push_sender.id = session_id;
                parent_id = None;
                title = "Demo";
                directory = dir;
                last_text = Some "done text";
                last_message_id = Some "msg_1";
                background = [];
                subagent_running = false;
              });
        send = (fun n -> sent := n :: !sent);
        clear = (fun ~ids ~time:_ -> cleared := ids @ !cleared);
        hook = None;
        now_ms = (fun () -> 10_000);
      }
  in
  Push_sender.watch watcher
    (Push_sender.Execution_succeeded
       { session_id = "ses_1"; idle_message_id = Some "msg_idle" });
  assert_eq "no step no turn" "0" (string_of_int (List.length !sent));
  Push_sender.watch watcher (Push_sender.Step_started { session_id = "ses_1" });
  Push_sender.watch watcher
    (Push_sender.Execution_succeeded
       { session_id = "ses_1"; idle_message_id = Some "msg_idle" });
  assert_eq "finished turn sent" "1" (string_of_int (List.length !sent));
  (match !sent with
   | [ n ] ->
       assert_eq "turn body" "Finished" n.Push_sender.body;
       assert_true "turn not attention" (not n.Push_sender.attention)
   | _ -> failwith "sent shape");
  Push_sender.watch watcher
    (Push_sender.Permission_asked
       {
         request_id = "per_1";
         session_id = "ses_1";
         action = "bash";
         resources = [ Json.String "ls" ];
         save = [];
         message = None;
         source = None;
       });
  assert_eq "permission sent" "2" (string_of_int (List.length !sent));
  Push_sender.watch watcher
    (Push_sender.Permission_replied
       { request_id = "per_1"; session_id = "ses_1" });
  assert_true "permission cleared" (List.mem "per_1" !cleared);
  (* viewed within 5s of idle does not clear; later does *)
  cleared := [];
  Push_sender.watch watcher
    (Push_sender.Session_viewed { session_id = "ses_1"; created = 12_000 });
  assert_true "early view kept" (!cleared = []);
  Push_sender.watch watcher
    (Push_sender.Session_viewed { session_id = "ses_1"; created = 16_000 });
  assert_true "late view clears" (List.mem "ses_1" !cleared);

  (* --- durable log + stats over a real database --- *)
  let db_path = Filename.concat dir "test.db" in
  let db =
    match Sqlite_store.open_store db_path with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  Server_gap.attach_db Server_gap.default_state db;
  let store = Session_store.create_store () in
  let session =
    match
      Session_store.create store ~id:"ses_stats" ~projectID:"proj"
        ~location:{ Session.directory = dir; workspaceID = None } ()
    with
    | Ok session -> session
    | Error _ -> failwith "session create"
  in
  let child =
    match
      Session_store.create store ~id:"ses_child" ~parentID:"ses_stats"
        ~projectID:"proj"
        ~location:{ Session.directory = dir; workspaceID = None } ()
    with
    | Ok session -> session
    | Error _ -> failwith "child create"
  in
  let now = Message.now_ms () in
  let user text =
    Message.User
      {
        base =
          { Message.id = Message.create_id (); metadata = None;
            time_created = now };
        text;
        files = None;
        agents = None;
        skills = None;
      }
  in
  let assistant ~model ~tokens ~cost content =
    Message.Assistant
      {
        base =
          { Message.id = Message.create_id (); metadata = None;
            time_created = now };
        agent = "build";
        model;
        credentialID = None;
        content;
        finish = Some "stop";
        rawFinish = None;
        cost = Some cost;
        tokens = Some tokens;
        error = None;
        time_first_token = None;
        time_streamed = None;
        snapshot = None;
        native = None;
        retry = None;
        time_completed = Some now;
      }
  in
  ignore (Session.add_message session (user "hello"));
  ignore
    (Session.add_message session
       (assistant
          ~model:
            { Message.id = "m1"; providerID = "p1"; variant = None }
          ~tokens:
            {
              Message.input = 100.;
              output = 50.;
              reasoning = 10.;
              cache_read = 5.;
              cache_write = 2.;
            }
          ~cost:0.5
          [
            Message.Text { text = "hi"; native = None };
            Message.Tool
              {
                id = "call1";
                name = "read";
                executed = None;
                native = None;
                state =
                  Message.Completed
                    {
                      input = [];
                      content = [ Message.ToolText { text = "x" } ];
                      metadata = None;
                    };
                time_created = now;
                time_ran = Some now;
                time_completed = Some (Int64.add now 40L);
              };
            Message.Tool
              {
                id = "call2";
                name = "bash";
                executed = None;
                native = None;
                state =
                  Message.Error
                    {
                      input = [];
                      error =
                        {
                          Message.type_ = "tool";
                          message = "boom";
                          status = None;
                          retryAfterMs = None;
                        };
                      content = None;
                      metadata = None;
                    };
                time_created = now;
                time_ran = Some now;
                time_completed = Some (Int64.add now 60L);
              };
          ]));
  ignore (Session.add_message child (user "sub prompt"));
  ignore
    (Session.add_message child
       (assistant
          ~model:
            { Message.id = "m2"; providerID = "p1"; variant = Some "high" }
          ~tokens:
            {
              Message.input = 10.;
              output = 5.;
              reasoning = 0.;
              cache_read = 0.;
              cache_write = 0.;
            }
          ~cost:0.1
          [ Message.Text { text = "sub"; native = None } ]));
  (* durable events through the publish path *)
  Server_gap.record_durable Server_gap.default_state
    ~type_:"session.created"
    ~data:
      (Json.Object [ ("sessionID", Json.String "ses_stats") ]);
  Server_gap.record_durable Server_gap.default_state
    ~type_:"session.text.delta"
    ~data:
      (Json.Object [ ("sessionID", Json.String "ses_stats") ]);
  ignore
    (Sqlite_store.event_append db ~aggregate_id:"ses_stats"
       ~type_:"session.usage.recorded"
       ~data:
         (Json.Object
            [
              ("sessionID", Json.String "ses_stats");
              ("source", Json.String "compaction");
              ("cost", Json.Number "0.25");
              ( "tokens",
                Json.Object
                  [
                    ("input", Json.Number "7");
                    ("output", Json.Number "3");
                    ("reasoning", Json.Number "0");
                    ( "cache",
                      Json.Object
                        [
                          ("read", Json.Number "0");
                          ("write", Json.Number "0");
                        ] );
                  ] );
            ]));
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj" store
  in
  let scall method_ path =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ())
  in
  let response = scall "GET" "/api/experimental/session/ses_stats/log" in
  assert_eq "log 200" "200" (string_of_int response.status);
  assert_true "log has created"
    (let needle = "session.created" in
     let rec go i =
       i + String.length needle <= String.length response.body
       && (String.sub response.body i (String.length needle) = needle
          || go (i + 1))
     in
     go 0);
  assert_true "log excludes ephemeral delta"
    (let needle = "session.text.delta" in
     let rec go i =
       i + String.length needle <= String.length response.body
       && (String.sub response.body i (String.length needle) = needle
          || go (i + 1))
     in
     not (go 0));
  assert_true "log synced seq"
    (let needle = "\"seq\":1" in
     let rec go i =
       i + String.length needle <= String.length response.body
       && (String.sub response.body i (String.length needle) = needle
          || go (i + 1))
     in
     go 0);
  let response =
    scall "GET" "/api/experimental/session/ses_stats/log?after=0"
  in
  assert_true "log after filters"
    (let needle = "session.created" in
     let rec go i =
       i + String.length needle <= String.length response.body
       && (String.sub response.body i (String.length needle) = needle
          || go (i + 1))
     in
     not (go 0));
  let response =
    scall "GET" "/api/experimental/session/stats?tools=detail"
  in
  assert_eq "stats 200" "200" (string_of_int response.status);
  let data = data_of response in
  let number name =
    Option.value (Option.bind (Json.find name data) Json.as_int)
      ~default:(-1)
  in
  assert_eq "stats sessions" "1" (string_of_int (number "sessions"));
  assert_eq "stats subagents" "1" (string_of_int (number "subagents"));
  assert_eq "stats prompts top only" "1"
    (string_of_int (number "prompts"));
  assert_eq "stats steps" "2" (string_of_int (number "steps"));
  (match Json.find "tokens" data with
   | Some tokens ->
       assert_eq "stats tokens input incl compaction" "117"
         (string_of_int
            (Option.value
               (Option.bind (Json.find "input" tokens) Json.as_int)
               ~default:(-1)))
   | None -> failwith "stats tokens");
  assert_eq "stats activeDays" "1" (string_of_int (number "activeDays"));
  assert_eq "stats streak" "1" (string_of_int (number "streak"));
  (match Json.find "tools" data with
   | Some tools -> (
       match Json.find "totals" tools with
       | Some totals ->
           assert_eq "tool calls" "2"
             (string_of_int
                (Option.value
                   (Option.bind (Json.find "calls" totals) Json.as_int)
                   ~default:(-1)));
           assert_eq "tool succeeded" "1"
             (string_of_int
                (Option.value
                   (Option.bind (Json.find "succeeded" totals) Json.as_int)
                   ~default:(-1)));
           assert_eq "tool failed" "1"
             (string_of_int
                (Option.value
                   (Option.bind (Json.find "failed" totals) Json.as_int)
                   ~default:(-1)))
       | None -> failwith "tool totals")
   | None -> failwith "stats tools");
  (match Json.find "models" data with
   | Some (Json.Array [ first; _second ]) ->
       (match Json.find "model" first with
        | Some model ->
            assert_eq "models sorted by tokens" "m1"
              (string_field "id" model)
        | None -> failwith "model ref")
   | _ -> failwith "stats models");
  print_endline "server3 ok"
