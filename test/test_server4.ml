open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let request_of method_ path ?(headers = []) ?(body = "") () =
  let header_text =
    String.concat ""
      (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers)
  in
  match
    Http_server.parse_request
      (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\n%scontent-length: %d\r\n\r\n%s"
         method_ path header_text (String.length body) body)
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

let int_field name json =
  match Json.find name json with
  | Some value -> Json.as_int value
  | None -> None

let data_of response =
  match Json.find "data" (json_of response) with
  | Some data -> data
  | None -> failwith "missing data envelope"

let temp_dir () =
  let dir = Filename.temp_file "server4" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

(* Masked client frame, as a browser would send. *)
let client_frame opcode payload =
  let mask = "\x01\x02\x03\x04" in
  let len = String.length payload in
  let header =
    if len < 126 then
      String.make 1 (Char.chr (0x80 lor opcode))
      ^ String.make 1 (Char.chr (0x80 lor len))
    else
      String.make 1 (Char.chr (0x80 lor opcode))
      ^ String.make 1 (Char.chr (0x80 lor 126))
      ^ String.make 1 (Char.chr (len lsr 8))
      ^ String.make 1 (Char.chr (len land 0xff))
  in
  header ^ mask
  ^ String.init len (fun i ->
        Char.chr (Char.code payload.[i] lxor Char.code mask.[i mod 4]))

let read_available fd timeout =
  Unix.set_nonblock fd;
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 65536 in
  let deadline = Unix.gettimeofday () +. timeout in
  let rec loop () =
    let readable, _, _ = Unix.select [ fd ] [] [] 0.05 in
    if readable <> [] then begin
      match Unix.read fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes buf chunk 0 n;
          loop ()
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) ->
          if Unix.gettimeofday () < deadline then loop ()
    end
    else if Unix.gettimeofday () < deadline then loop ()
  in
  loop ();
  Unix.clear_nonblock fd;
  Buffer.contents buf

let () =
  let dir = temp_dir () in

  (* --- automation scheduling: firstDue on create --- *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  let create trigger action =
    call state "POST" "/api/experimental/automation"
      ~body:
        ("{\"name\":\"job\",\"directory\":\"" ^ dir ^ "\",\"trigger\":"
       ^ trigger ^ ",\"action\":" ^ action ^ "}")
      ()
  in
  let shell_action = {|{"type":"shell","command":"echo tick"}|} in
  let before = now_ms () in
  let response =
    create {|{"type":"every","every":"5 minutes"}|} shell_action
  in
  assert_eq "every create" "200" (string_of_int response.status);
  let every_item = data_of response in
  let every_id = string_field "id" every_item in
  (match int_field "nextDueAt" every_item with
   | Some due ->
       assert_true "every nextDueAt = now + interval"
         (due >= before + 300_000 && due <= now_ms () + 300_000)
   | None -> failwith "every nextDueAt missing");
  (* too-frequent every is rejected with the original wording *)
  let response = create {|{"type":"every","every":"30 seconds"}|} shell_action in
  assert_true "every too frequent rejected" (response.status >= 400);
  assert_true "every wording"
    (contains response.body "every must be at least 1 minute");
  (* at in the past / invalid *)
  let response =
    create {|{"type":"at","at":"2020-01-01T00:00:00Z"}|} shell_action
  in
  assert_true "at past rejected"
    (contains response.body "Time is in the past");
  let response = create {|{"type":"at","at":"soon"}|} shell_action in
  assert_true "at invalid rejected" (contains response.body "Invalid time");
  (* cron next slot: daily 09:30 UTC *)
  let response =
    create {|{"type":"cron","cron":"30 9 * * *","tz":"UTC"}|} shell_action
  in
  assert_eq "cron create" "200" (string_of_int response.status);
  (match int_field "nextDueAt" (data_of response) with
   | Some due ->
       let tm = Unix.gmtime (float_of_int due /. 1000.) in
       assert_true "cron slot 09:30 UTC"
         (tm.Unix.tm_hour = 9 && tm.Unix.tm_min = 30 && due > now_ms ())
   | None -> failwith "cron nextDueAt missing");
  let response =
    create {|{"type":"cron","cron":"* * * * * *"}|} shell_action
  in
  assert_true "cron sub-minute rejected"
    (contains response.body "cron must run at most once a minute");

  (* --- tick: due timer runs, advances keeping phase, late outcome --- *)
  let due = before - 120_000 in
  let item =
    Json.Object
      [
        ("id", Json.String "aut_due");
        ("name", Json.String "due");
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
            [
              ("type", Json.String "shell");
              ("command", Json.String "echo ticked");
            ] );
        ("status", Json.String "active");
        ("nextDueAt", Json.Number (string_of_int due));
        ("runCount", Json.Number "0");
      ]
  in
  Server_gap.seed state "automation" [ item ];
  let ran = Server_gap.automation_tick state ~now:before in
  assert_eq "tick ran one" "1" (string_of_int (List.length ran));
  let updated = List.hd ran in
  assert_eq "tick outcome late" "late" (string_field "lastOutcome" updated);
  assert_true "tick output" (contains (string_field "lastOutput" updated) "ticked");
  (match int_field "nextDueAt" updated with
   | Some next ->
       assert_true "tick next slot after now, phase kept"
         (next > before && (next - due) mod 300_000 = 0)
   | None -> failwith "tick nextDueAt missing");
  assert_eq "tick runCount" "1"
    (string_of_int (Option.value (int_field "runCount" updated) ~default:0));
  (* not due again immediately *)
  assert_eq "tick idle" "0"
    (string_of_int
       (List.length (Server_gap.automation_tick state ~now:before)));
  (* paused never runs *)
  let paused =
    Json.Object
      [
        ("id", Json.String "aut_paused");
        ("name", Json.String "paused");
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
            [
              ("type", Json.String "shell");
              ("command", Json.String "echo nope");
            ] );
        ("status", Json.String "paused");
        ("nextDueAt", Json.Number (string_of_int (before - 1000)));
        ("runCount", Json.Number "0");
      ]
  in
  Server_gap.seed state "automation" [ paused ];
  assert_eq "tick paused skipped" "0"
    (string_of_int
       (List.length (Server_gap.automation_tick state ~now:before)));
  ignore every_id;

  (* --- browser tunnel WS upgrade --- *)
  let state = Server_gap.make_state ~directory:dir () in
  let received = ref [] in
  let socket_ref = ref None in
  let issued =
    Server_gap.issue_browser_ticket state ~session_id:"ses_1"
      ~connection_id:"conn_1" ~generation:1 ~directory:dir
      ~on_upgrade:(fun socket ->
        socket_ref := Some socket;
        fun message -> received := message :: !received)
      ()
  in
  let ticket =
    match issued with
    | Ok json -> string_field "ticket" json
    | Error message -> failwith message
  in
  assert_true "browser ticket issued" (ticket <> "");
  let route =
    match
      Protocol.match_route ~method_:"GET"
        ~path:"/api/experimental/browser/tunnel"
    with
    | Some (route, _) -> route
    | None -> failwith "browser tunnel route missing"
  in
  let upgrade_request ticket session =
    request_of "GET" "/api/experimental/browser/tunnel"
      ~headers:
        [
          ("host", "localhost");
          ("upgrade", "websocket");
          ("connection", "Upgrade");
          ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==");
          ("sec-websocket-version", "13");
          ("x-opencode-browser-ticket", ticket);
          ("x-opencode-browser-session", session);
          ("x-opencode-browser-connection", "conn_1");
          ("x-opencode-browser-protocol", "1");
          ("location[directory]", dir);
        ]
      ()
  in
  (* wrong session: 403, ticket not consumed *)
  let server_fd, client_fd =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  (match
     Server_gap.socket_connect state ~password:None
       (upgrade_request ticket "ses_other")
       route [] server_fd
   with
   | Some (Error response) ->
       assert_eq "browser wrong session 403" "403"
         (string_of_int response.status)
   | _ -> failwith "browser wrong session accepted");
  Unix.close server_fd;
  Unix.close client_fd;
  (* correct binding upgrades; binary frames flow both ways *)
  let server_fd, client_fd =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let conn =
    match
      Server_gap.socket_connect state ~password:None
        (upgrade_request ticket "ses_1")
        route [] server_fd
    with
    | Some (Ok conn) -> conn
    | Some (Error response) ->
        failwith ("browser upgrade refused " ^ string_of_int response.status)
    | None -> failwith "browser upgrade not handled"
  in
  let handshake = read_available client_fd 1.0 in
  assert_true "browser 101" (contains handshake "101 Switching Protocols");
  Http_server.write_all client_fd (client_frame 2 "hello-tunnel");
  Pty_socket.readable conn;
  assert_true "browser inbound frame" (!received = [ "hello-tunnel" ]);
  (match !socket_ref with
   | Some socket -> socket.Server_gap.send_binary "reply-bytes"
   | None -> failwith "browser socket not handed over");
  Pty_socket.tick conn;
  let outbound = read_available client_fd 1.0 in
  assert_true "browser outbound frame" (contains outbound "reply-bytes");
  (* ticket is single-use *)
  let server_fd2, client_fd2 =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  (match
     Server_gap.socket_connect state ~password:None
       (upgrade_request ticket "ses_1")
       route [] server_fd2
   with
   | Some (Error response) ->
       assert_eq "browser ticket replay 403" "403"
         (string_of_int response.status)
   | _ -> failwith "browser ticket replay accepted");
  Unix.close server_fd2;
  Unix.close client_fd2;
  Pty_socket.close conn;
  Unix.close client_fd;

  (* --- mcp.client WS upgrade: attach + tools --- *)
  let state = Server_gap.make_state ~directory:dir () in
  let route =
    match
      Protocol.match_route ~method_:"GET"
        ~path:"/api/experimental/client-mcp"
    with
    | Some (route, _) -> route
    | None -> failwith "mcp client route missing"
  in
  let server_fd, client_fd =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let conn =
    match
      Server_gap.socket_connect state ~password:None
        (request_of "GET" "/api/experimental/client-mcp?name=demo"
           ~headers:
             [
               ("host", "localhost");
               ("upgrade", "websocket");
               ("connection", "Upgrade");
               ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==");
               ("sec-websocket-version", "13");
             ]
           ())
        route [] server_fd
    with
    | Some (Ok conn) -> conn
    | Some (Error response) ->
        failwith ("mcp upgrade refused " ^ string_of_int response.status)
    | None -> failwith "mcp upgrade not handled"
  in
  let handshake = read_available client_fd 1.0 in
  assert_true "mcp 101" (contains handshake "101 Switching Protocols");
  (* Answer the client's JSON-RPC requests like a client-hosted MCP
     server: discover refused, initialize ok, tools/list one tool. *)
  (* Server frames are unmasked; Websocket.feed is the client-frame
     parser, so decode the payloads directly here. *)
  let server_frames text =
    let len = String.length text in
    let rec go offset acc =
      if len - offset < 2 then List.rev acc
      else
        let short = Char.code text.[offset + 1] land 0x7f in
        let header, payload_len =
          if short < 126 then (2, short)
          else if short = 126 && len - offset >= 4 then
            ( 4,
              (Char.code text.[offset + 2] lsl 8)
              lor Char.code text.[offset + 3] )
          else (2, 0)
        in
        if len - offset < header + payload_len then List.rev acc
        else
          go
            (offset + header + payload_len)
            (String.sub text (offset + header) payload_len :: acc)
    in
    go 0 []
  in
  let pending_text = ref "" in
  let answered = ref [] in
  let deadline = Unix.gettimeofday () +. 10.0 in
  let rec pump () =
    if
      List.mem "tools/list" !answered
      || Unix.gettimeofday () > deadline
    then ()
    else begin
      let readable, _, _ = Unix.select [ client_fd ] [] [] 0.05 in
      if readable <> [] then begin
        let chunk = Bytes.create 65536 in
        (match Unix.read client_fd chunk 0 (Bytes.length chunk) with
         | 0 -> ()
         | n -> (
             pending_text := !pending_text ^ Bytes.sub_string chunk 0 n;
             let payloads = server_frames !pending_text in
             pending_text := "";
             List.iter
                   (fun payload ->
                     match Json.parse payload with
                     | Ok (Json.Object fields) -> (
                         let id =
                           Option.value (List.assoc_opt "id" fields)
                             ~default:Json.Null
                         in
                         match List.assoc_opt "method" fields with
                         | Some (Json.String "server/discover") ->
                             answered := "server/discover" :: !answered;
                             Http_server.write_all client_fd
                               (client_frame 1
                                  (Json.to_string
                                     (Json.Object
                                        [
                                          ("jsonrpc", Json.String "2.0");
                                          ("id", id);
                                          ( "error",
                                            Json.Object
                                              [
                                                ( "code",
                                                  Json.Number "-32601" );
                                                ( "message",
                                                  Json.String
                                                    "Method not found" );
                                              ] );
                                        ])))
                         | Some (Json.String "initialize") ->
                             answered := "initialize" :: !answered;
                             Http_server.write_all client_fd
                               (client_frame 1
                                  (Json.to_string
                                     (Json.Object
                                        [
                                          ("jsonrpc", Json.String "2.0");
                                          ("id", id);
                                          ( "result",
                                            Json.Object
                                              [
                                                ( "protocolVersion",
                                                  Json.String "2025-11-25" );
                                                ( "capabilities",
                                                  Json.Object
                                                    [
                                                      ( "tools",
                                                        Json.Object [] );
                                                    ] );
                                                ( "serverInfo",
                                                  Json.Object
                                                    [
                                                      ( "name",
                                                        Json.String "demo" );
                                                      ( "version",
                                                        Json.String "1" );
                                                    ] );
                                              ] );
                                        ])))
                         | Some (Json.String "tools/list") ->
                             answered := "tools/list" :: !answered;
                             Http_server.write_all client_fd
                               (client_frame 1
                                  (Json.to_string
                                     (Json.Object
                                        [
                                          ("jsonrpc", Json.String "2.0");
                                          ("id", id);
                                          ( "result",
                                            Json.Object
                                              [
                                                ( "tools",
                                                  Json.Array
                                                    [
                                                      Json.Object
                                                        [
                                                          ( "name",
                                                            Json.String
                                                              "ping" );
                                                          ( "inputSchema",
                                                            Json.Object
                                                              [
                                                                ( "type",
                                                                  Json.String
                                                                    "object" );
                                                              ] );
                                                        ];
                                                    ] );
                                              ] );
                                        ])))
                         | _ -> ())
                     | _ -> ())
                   payloads));
      end;
      Pty_socket.readable conn;
      Pty_socket.tick conn;
      pump ()
    end
  in
  pump ();
  assert_true "mcp initialize answered" (List.mem "initialize" !answered);
  assert_true "mcp tools/list answered" (List.mem "tools/list" !answered);
  (* attach completes on its thread; wait for the stack *)
  let deadline = Unix.gettimeofday () +. 5.0 in
  let rec wait_tools () =
    match Server_gap.mcp_attached_tools state "demo" with
    | [] when Unix.gettimeofday () < deadline ->
        Pty_socket.readable conn;
        Pty_socket.tick conn;
        Unix.sleepf 0.05;
        wait_tools ()
    | tools -> tools
  in
  let tools = wait_tools () in
  assert_eq "mcp attached tool count" "1" (string_of_int (List.length tools));
  assert_eq "mcp attached tool name" "ping" (List.hd tools).Mcp.name;
  Pty_socket.close conn;
  Unix.close client_fd;

  (* --- session.shell events + synthetic --- *)
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let call_handlers method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ~body ())
  in
  let created =
    call_handlers "POST" "/api/session"
      ~body:{|{"id":"ses_shell","title":"t"}|} ()
  in
  assert_true "shell session created" (created.status < 300);
  ignore (Server_gap.drain_events Server_gap.default_state);
  let response =
    call_handlers "POST" "/api/session/ses_shell/shell"
      ~body:{|{"command":"echo shell-hello"}|} ()
  in
  assert_true "shell ok" (response.status < 300);
  let events = Server_gap.drain_events Server_gap.default_state in
  let types = List.map fst events in
  assert_true "shell started event"
    (List.mem "session.shell.started" types);
  assert_true "shell ended event" (List.mem "session.shell.ended" types);
  let ended =
    List.find (fun (type_, _) -> type_ = "session.shell.ended") events
    |> snd
  in
  (match Json.find "output" ended with
   | Some output ->
       assert_true "shell ended output"
         (contains (string_field "output" output) "shell-hello")
   | None -> failwith "shell ended missing output");
  let inbox =
    call_handlers "GET" "/api/session/ses_shell/inbox" ()
  in
  assert_true "shell synthetic admitted"
    (contains inbox.body "shell-hello"
    && contains inbox.body "executed by the user");

  (* --- session.log replay frames (follow tail reuses them) --- *)
  let db =
    match Sqlite_store.open_store (Filename.concat dir "log.db") with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  Server_gap.attach_db Server_gap.default_state db;
  Server_gap.record_durable Server_gap.default_state
    ~type_:"session.shell.started"
    ~data:
      (Json.Object
         [
           ("sessionID", Json.String "ses_shell");
           ("shell", Json.Object [ ("id", Json.String "sh_1") ]);
         ]);
  Server_gap.record_durable Server_gap.default_state
    ~type_:"session.shell.ended"
    ~data:
      (Json.Object
         [
           ("sessionID", Json.String "ses_shell");
           ("shell", Json.Object [ ("id", Json.String "sh_1") ]);
         ]);
  let events, watermark =
    Server_handlers.session_log_replay "ses_shell" (-1)
  in
  assert_eq "log replay count" "2" (string_of_int (List.length events));
  assert_true "log watermark" (watermark <> None);
  let frame =
    Server_handlers.session_log_frame "ses_shell" (List.hd events)
  in
  assert_true "log frame shape"
    (contains frame "session.shell.started"
    && contains frame "\"aggregateID\":\"ses_shell\"");
  let synced =
    Server_handlers.session_log_synced_frame "ses_shell" watermark
  in
  assert_true "log synced frame" (contains synced "log.synced");
  let after_first, _ =
    Server_handlers.session_log_replay "ses_shell"
      (List.hd events).Sqlite_store.seq
  in
  assert_eq "log replay after" "1"
    (string_of_int (List.length after_first));

  print_endline "test_server4 ok"
