open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let drain sub =
  let rec go acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> go (frame :: acc)
    | _ -> List.rev acc
  in
  go []

let events_of frames =
  List.map
    (fun frame ->
      let body = String.sub frame 6 (String.length frame - 8) in
      match Json.parse body with
      | Ok json -> json
      | Error e -> failwith (Json.error_to_string e))
    frames

let type_of event =
  match Json.find "type" event with
  | Some (Json.String t) -> t
  | _ -> failwith "event without type"

let data_of event =
  match Json.find "data" event with
  | Some data -> data
  | None -> failwith "event without data"

let field name json = Json.find name json

let () =
  let bus = Server_sse.create_bus () in
  let producer =
    Server_events.create ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" bus
  in
  let sub = Server_sse.subscribe bus () in
  let session =
    Session.create ~agent:"build"
      ~location:{ Session.directory = "/work"; workspaceID = None }
      ~model:{ Message.id = "gpt-x"; providerID = "openai"; variant = None }
      ~title:"hello" "ses_1"
  in
  Server_events.session_created producer session;
  Server_events.session_agent_selected producer ~session_id:"ses_1"
    ~agent:"plan" ~previous:"build" ();
  Server_events.session_model_selected producer ~session_id:"ses_1"
    ~model:{ Message.id = "gpt-y"; providerID = "openai"; variant = Some "high" }
    ~previous:{ Message.id = "gpt-x"; providerID = "openai"; variant = None }
    ();
  Server_events.session_renamed producer ~session_id:"ses_1" ~title:"renamed";
  Server_events.inbox_enqueued producer ~location:true ~session_id:"ses_1" ~inbox_id:"msg_1"
    ~item:(Json.Object [ ("id", Json.String "msg_1") ]);
  Server_events.inbox_delivered producer ~session_id:"ses_1" ~inbox_id:"msg_1";
  Server_events.execution_started producer ~session_id:"ses_1";
  Server_events.text_delta producer ~session_id:"ses_1"
    ~assistant_message_id:"msg_2" ~ordinal:0 ~delta:"hi";
  Server_events.tool_called producer ~session_id:"ses_1"
    ~assistant_message_id:"msg_2" ~id:"call_1"
    ~input:(Json.Object [ ("path", Json.String "/work/a") ]) ~executed:true ();
  Server_events.execution_succeeded producer ~session_id:"ses_1";
  Server_events.status_idle producer ~session_id:"ses_1";
  let request =
    Permission.make_request ~id:"per_1" ~session_id:"ses_1" ~action:"edit"
      ~resources:[ "/work/a" ] ~save:[ "*" ]
      ~source:{ Permission.message_id = "msg_2"; id = "call_1" }
      ()
  in
  Server_events.permission_asked producer request;
  Server_events.permission_replied producer ~session_id:"ses_1"
    ~request_id:"per_1" ~reply:Permission.Once;
  Server_events.session_deleted producer ~session_id:"ses_1";
  let events = events_of (drain sub) in
  assert_true "event order"
    (List.map type_of events
    = [
        "session.created";
        "session.agent.selected";
        "session.model.selected";
        "session.renamed";
        "session.inbox.enqueued";
        "session.inbox.delivered";
        "session.execution.started";
        "session.text.delta";
        "session.tool.called";
        "session.execution.succeeded";
        "session.status";
        "session.idle";
        "permission.asked";
        "permission.replied";
        "session.deleted";
      ]);
  let created = data_of (List.hd events) in
  assert_true "created sessionID"
    (field "sessionID" created = Some (Json.String "ses_1"));
  assert_true "created projectID"
    (field "projectID" created = Some (Json.String "proj_1"));
  assert_true "created location"
    (field "location" created
    = Some (Json.Object [ ("directory", Json.String "/work") ]));
  assert_true "created version"
    (field "version" created = Some (Json.String "2.5.1"));
  assert_true "created title"
    (field "title" created = Some (Json.String "hello"));
  assert_true "created omits parentID" (field "parentID" created = None);
  let asked = data_of (List.nth events 12) in
  assert_true "asked id" (field "id" asked = Some (Json.String "per_1"));
  assert_true "asked action" (field "action" asked = Some (Json.String "edit"));
  assert_true "asked source"
    (field "source" asked
    = Some
        (Json.Object
           [
             ("type", Json.String "tool");
             ("messageID", Json.String "msg_2");
             ("id", Json.String "call_1");
           ]));
  assert_true "asked omits required" (field "required" asked = None);
  let replied = data_of (List.nth events 13) in
  assert_true "replied reply"
    (field "reply" replied = Some (Json.String "once"));
  (* types filter applies to producers *)
  let filtered =
    Server_sse.subscribe bus ~types:[ "permission.asked" ] ()
  in
  Server_events.session_renamed producer ~session_id:"ses_1" ~title:"x";
  Server_events.permission_asked producer request;
  let filtered_events = events_of (drain filtered) in
  assert_true "types filter"
    (List.map type_of filtered_events = [ "permission.asked" ]);
  Server_sse.close bus filtered;

  (* runner / multistep adapters *)
  let item : Session_runner.inbox_item =
    {
      id = "msg_9";
      session_id = "ses_1";
      text = "do it";
      delivery = Session_runner.Steer;
      seq = 1;
      time_created = 42L;
    }
  in
  Server_events.publish_runner_event producer
    (Session_runner.Prompt_admitted item);
  Server_events.publish_runner_event producer
    (Session_runner.Prompt_promoted item);
  Server_events.publish_multistep_event producer
    (Runner_multistep.Permission_asked request);
  Server_events.publish_runner_event producer
    (Session_runner.Idle
       { session_id = "ses_1"; outcome = "succeeded"; error = None });
  let adapter_events = events_of (drain sub) in
  (* first frame is the earlier filtered-section rename *)
  assert_true "adapter order"
    (List.map type_of adapter_events
    = [
        "session.renamed";
        "permission.asked";
        "session.inbox.enqueued";
        "session.inbox.delivered";
        "session.execution.started";
        "session.status";
        "permission.asked";
        "session.execution.succeeded";
        "session.status";
        "session.idle";
      ]);
  let enqueued = data_of (List.nth adapter_events 2) in
  assert_true "enqueued inboxID"
    (field "inboxID" enqueued = Some (Json.String "msg_9"));
  (match field "item" enqueued with
   | Some item_json ->
       assert_true "enqueued item payload"
         (field "payload" item_json
         = Some (Json.Object [ ("text", Json.String "do it") ]));
       assert_true "enqueued item delivery"
         (field "delivery" item_json = Some (Json.String "steer"))
   | None -> failwith "enqueued without item");
  Server_sse.close bus sub;

  (* handler wrapper publishes lifecycle events *)
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let bus2 = Server_sse.create_bus () in
  let producer2 = Server_events.of_context ctx bus2 in
  let sub2 = Server_sse.subscribe bus2 () in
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
    Http_server.handle ~handler:(Server_events.handler ctx producer2) request
  in
  let created =
    call "POST" "/api/session"
      ~body:{|{"id":"ses_2","title":"t","agent":"build"}|} ()
  in
  assert_true "handler create status" (created.status < 300);
  let prompt =
    call "POST" "/api/session/ses_2/prompt" ~body:{|{"text":"hello"}|} ()
  in
  assert_true "handler prompt status" (prompt.status < 300);
  let renamed =
    call "PATCH" "/api/session/ses_2" ~body:{|{"title":"t2"}|} ()
  in
  assert_true "handler update status" (renamed.status < 300);
  let switched =
    call "POST" "/api/session/ses_2/agent" ~body:{|{"agent":"plan"}|} ()
  in
  assert_true "handler switch status" (switched.status < 300);
  let missing = call "DELETE" "/api/session/ses_nope" () in
  assert_true "handler missing status" (missing.status >= 400);
  let removed = call "DELETE" "/api/session/ses_2" () in
  assert_true "handler remove status" (removed.status < 300);
  let handler_events = events_of (drain sub2) in
  assert_true "handler event order"
    (List.map type_of handler_events
    = [
        "session.created";
        "session.inbox.enqueued";
        "session.renamed";
        "session.agent.selected";
        "session.deleted";
      ]);
  let selected = data_of (List.nth handler_events 3) in
  assert_true "selected previous"
    (field "previous" selected = Some (Json.String "build"));
  Server_sse.close bus2 sub2;

  (* serve: stream observes a mutation made over HTTP *)
  let store3 = Session_store.create_store () in
  let ctx3 =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" store3
  in
  let bus3 = Server_sse.create_bus () in
  let producer3 = Server_events.of_context ctx3 bus3 in
  let listen_fd = Http_server.listen ~port:0 () in
  let port =
    match Unix.getsockname listen_fd with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "no port"
  in
  let stop = ref false in
  (match Unix.fork () with
   | 0 ->
       Server_events.serve_fd ~heartbeat:0.2
         ~should_stop:(fun () -> !stop)
         ~ctx:ctx3 producer3 listen_fd;
       exit 0
   | pid ->
       Unix.close listen_fd;
       let connect () =
         let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
         Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
         fd
       in
       let read_until fd needle =
         Unix.set_nonblock fd;
         let buf = Buffer.create 1024 in
         let chunk = Bytes.create 4096 in
         let deadline = Unix.gettimeofday () +. 5.0 in
         let rec loop () =
           if contains (Buffer.contents buf) needle then Buffer.contents buf
           else if Unix.gettimeofday () > deadline then Buffer.contents buf
           else begin
             let readable, _, _ = Unix.select [ fd ] [] [] 0.05 in
             if readable <> [] then begin
               match Unix.read fd chunk 0 (Bytes.length chunk) with
               | 0 -> Buffer.contents buf
               | n ->
                   Buffer.add_subbytes buf chunk 0 n;
                   loop ()
               | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> loop ()
             end
             else loop ()
           end
         in
         let result = loop () in
         Unix.clear_nonblock fd;
         result
       in
       let stream = connect () in
       Http_server.write_all stream
         "GET /api/event HTTP/1.1\r\nhost: localhost\r\nhost: localhost\r\n\r\n";
       let head = read_until stream "server.connected" in
       assert_true "serve connected frame" (contains head "server.connected");
       assert_true "serve sse headers"
         (contains head "text/event-stream");
       let mutation = connect () in
       let body = {|{"id":"ses_3","title":"live"}|} in
       Http_server.write_all mutation
         (Printf.sprintf
            "POST /api/session HTTP/1.1\r\nhost: localhost\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
            (String.length body) body);
       let response = read_until mutation "ses_3" in
       assert_true "serve mutation response" (contains response "ses_3");
       Unix.close mutation;
       let streamed = read_until stream "session.created" in
       assert_true "serve streamed created"
         (contains streamed "session.created");
       assert_true "serve streamed sessionID" (contains streamed "ses_3");
       Unix.close stream;
       Unix.kill pid Sys.sigterm;
       ignore (Unix.waitpid [] pid));
  print_endline "test_server_events ok"
