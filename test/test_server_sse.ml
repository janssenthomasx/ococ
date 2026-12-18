open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let event type_ =
  Server_sse.make_event ~type_ ~data:(Json.Object []) ()

let drain sub =
  let rec go acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> go (frame :: acc)
    | Some (Error error) -> (List.rev acc, Some error)
    | None -> (List.rev acc, None)
  in
  go []

let read_until fd needle timeout =
  Unix.set_nonblock fd;
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let deadline = Unix.gettimeofday () +. timeout in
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

let connect port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  fd

let () =
  assert (Server_sse.subscriber_capacity = 4096);
  assert (Server_sse.heartbeat_interval = 15.0);
  assert (Server_sse.heartbeat_frame = ": heartbeat\n\n");

  (* Bus: all events by default, types filter, non-public dropped *)
  let bus = Server_sse.create_bus () in
  let all = Server_sse.subscribe bus () in
  let only_created =
    Server_sse.subscribe bus ~types:[ "session.created" ] ()
  in
  let empty_types = Server_sse.subscribe bus ~types:[] () in
  Server_sse.publish bus (event "session.created");
  Server_sse.publish bus (event "session.deleted");
  Server_sse.publish bus (event "rpc.custom.thing");
  Server_sse.publish bus (event "not.a.public.event");
  Server_sse.publish bus (Json.Object [ ("data", Json.Object []) ]);
  let frames, failure = drain all in
  assert (List.length frames = 3 && failure = None);
  assert (contains (List.hd frames) "\"type\":\"session.created\"");
  assert (contains (List.hd frames) "\"id\":\"evt_");
  let frames, _ = drain only_created in
  assert (List.length frames = 1);
  let frames, _ = drain empty_types in
  assert (List.length frames = 3);
  assert (Server_sse.subscriber_count bus = 3);
  Server_sse.close bus all;
  assert (Server_sse.subscriber_count bus = 2);
  Server_sse.publish bus (event "session.created");
  assert (Server_sse.poll all = None);

  (* Slow consumer: bounded queue overflows and fails only that stream *)
  let bus = Server_sse.create_bus ~capacity:2 () in
  let slow = Server_sse.subscribe bus () in
  let fast = Server_sse.subscribe bus () in
  Server_sse.publish bus (event "session.created");
  ignore (drain fast);
  Server_sse.publish bus (event "session.created");
  ignore (drain fast);
  Server_sse.publish bus (event "session.created");
  let frames, failure = drain slow in
  assert (List.length frames = 2);
  (match failure with
   | Some (Server_sse.Subscriber_overflow { capacity }) ->
       assert (capacity = 2)
   | _ -> assert false);
  assert (Server_sse.subscriber_count bus = 1);
  let frames, failure = drain fast in
  assert (List.length frames = 1 && failure = None);

  (* Encoding failure fails every subscriber *)
  let bus =
    Server_sse.create_bus
      ~encode:(fun _ -> failwith "boom")
      ()
  in
  let a = Server_sse.subscribe bus () in
  let b = Server_sse.subscribe bus () in
  Server_sse.publish bus (event "session.created");
  (match (Server_sse.failure a, Server_sse.failure b) with
   | Some (Server_sse.Encoding_error _), Some (Server_sse.Encoding_error _) ->
       ()
   | _ -> assert false);
  assert (Server_sse.subscriber_count bus = 0);

  (* Extension send bypasses the types filter; failed open is dropped *)
  let bus =
    Server_sse.create_bus
      ~extensions:
        [
          {
            Server_sse.open_ =
              (fun _stream send -> send (event "session.deleted"));
          };
          { Server_sse.open_ = (fun _ _ -> failwith "nope") };
        ]
      ()
  in
  let sub = Server_sse.subscribe bus ~types:[ "session.created" ] () in
  let frames, _ = drain sub in
  assert (List.length frames = 1);
  assert (contains (List.hd frames) "session.deleted");

  (* types query: repeated params, validation against protocol types *)
  let request =
    match
      Http_server.parse_request
        "GET /api/event?types=session.created&types=rpc.x HTTP/1.1\r\nhost: localhost\r\n\
         Host: x\r\n\r\n"
    with
    | Ok r -> r
    | Error e -> failwith e
  in
  assert (
    Server_sse.types_of_request request
    = Some [ "session.created"; "rpc.x" ]);
  assert (Server_sse.invalid_types [ "session.created"; "rpc.x" ] = []);
  assert (Server_sse.invalid_types [ "bogus" ] = [ "bogus" ]);

  (* Socket integration: handlers mounted next to the long-lived stream *)
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~version:"2.5.1" store
  in
  let bus =
    Server_sse.create_bus
      ~extensions:
        [
          {
            Server_sse.open_ =
              (fun _stream send -> send (event "session.created"));
          };
        ]
      ()
  in
  let listen_fd = Http_server.listen ~port:0 () in
  let port = Http_server.port_of_socket listen_fd in
  (match Unix.fork () with
   | 0 ->
       (try
          Server_sse.serve_fd ~password:"secret" ~heartbeat:0.1 ~bus ~ctx
            listen_fd
        with _ -> ());
       exit 0
   | child ->
       Unix.close listen_fd;
       (* ordinary handler still answers while the stream is open *)
       let fd = connect port in
       Http_server.write_all fd
         "GET /api/event?types=session.created HTTP/1.1\r\nhost: localhost\r\nHost: x\r\n\
          Authorization: Basic b3BlbmNvZGU6c2VjcmV0\r\n\r\n";
       let received = read_until fd ": heartbeat" 5.0 in
       assert (contains received "200 OK");
       assert (contains received "content-type: text/event-stream");
       assert (contains received "cache-control: no-cache, no-transform");
       assert (contains received "\"type\":\"server.connected\"");
       assert (contains received "\"stream\":\"");
       assert (contains received "\"type\":\"session.created\"");
       assert (contains received ": heartbeat\n\n");
       let info = connect port in
       Http_server.write_all info
         "GET /api/info HTTP/1.1\r\nhost: localhost\r\nHost: x\r\n\
          Authorization: Basic b3BlbmNvZGU6c2VjcmV0\r\n\r\n";
       let received = read_until info "\"version\":\"2.5.1\"" 5.0 in
       assert (contains received "200 OK");
       Unix.close info;
       Unix.close fd;
       (* unauthenticated event subscribe is rejected, not streamed *)
       let fd = connect port in
       Http_server.write_all fd
         "GET /api/event HTTP/1.1\r\nhost: localhost\r\nHost: x\r\n\r\n";
       let received = read_until fd "Authentication required" 5.0 in
       assert (contains received "401");
       Unix.close fd;
       (* unknown event type is rejected *)
       let fd = connect port in
       Http_server.write_all fd
         "GET /api/event?types=bogus HTTP/1.1\r\nhost: localhost\r\nHost: x\r\n\
          Authorization: Basic b3BlbmNvZGU6c2VjcmV0\r\n\r\n";
       let received = read_until fd "Unknown event type: bogus" 5.0 in
       assert (contains received "400");
       Unix.close fd;
       Unix.kill child Sys.sigkill;
       ignore (Unix.waitpid [] child));
  print_endline "test_server_sse ok"
