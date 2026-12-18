open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let wait_until name condition =
  let deadline = Unix.gettimeofday () +. 5.0 in
  let rec go () =
    if condition () then ()
    else if Unix.gettimeofday () > deadline then
      failwith ("timeout waiting: " ^ name)
    else begin
      Unix.sleepf 0.02;
      go ()
    end
  in
  go ()

let string_field name json =
  match Json.find name json with Some (Json.String s) -> s | _ -> ""

let () =
  Random.self_init ();
  let dir = Filename.temp_file "pty-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;

  (* --- wire protocol helpers (pty/protocol.ts) --- *)
  assert_eq "meta frame" "\x00{\"cursor\":42}" (Pty.meta_frame 42);
  assert_eq "chunks" "3"
    (string_of_int
       (List.length (Pty.chunks (String.make (Pty.replay_chunk * 2 + 1) 'x'))));
  assert_true "decode utf8" (Pty.decode_input "héllo" = Some "héllo");
  assert_true "decode invalid" (Pty.decode_input "\xff\xfe" = None);

  (* --- websocket codec (RFC 6455 vectors) --- *)
  assert_eq "accept key" "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    (Websocket.accept_key "dGhlIHNhbXBsZSBub25jZQ==");
  let parser = Websocket.make_parser () in
  (* Masked client text frame "Hi" with mask 0x01020304. *)
  let masked =
    String.of_seq
      (List.to_seq
         [ '\x81'; '\x82'; '\x01'; '\x02'; '\x03'; '\x04';
           Char.chr (Char.code 'H' lxor 0x01);
           Char.chr (Char.code 'i' lxor 0x02) ])
  in
  (match Websocket.feed parser masked with
   | Websocket.Frames [ frame ] ->
       assert_eq "masked payload" "Hi" frame.Websocket.payload;
       assert_true "masked fin" frame.fin
   | _ -> failwith "masked frame parse");
  (match Websocket.feed (Websocket.make_parser ()) "\x81\x02Hi" with
   | Websocket.Protocol_error _ -> ()
   | _ -> failwith "unmasked frame must be a protocol error");

  (* --- tickets: single use, exact scope (pty/ticket.ts) --- *)
  let tickets = Pty.Ticket.make () in
  let scope = Pty.Ticket.scope ~directory:dir "pty_1" in
  let ticket, expires_in = Pty.Ticket.issue tickets scope in
  assert_eq "ticket ttl" "60" (string_of_int expires_in);
  assert_true "ticket wrong scope"
    (not
       (Pty.Ticket.consume tickets
          (Pty.Ticket.scope ~directory:"/elsewhere" "pty_1")
          ticket));
  assert_true "ticket consume" (Pty.Ticket.consume tickets scope ticket);
  assert_true "ticket single use"
    (not (Pty.Ticket.consume tickets scope ticket));

  (* --- ordinary PTY registry --- *)
  let events = ref [] in
  let registry =
    Pty.make_registry
      ~on_event:(fun type_ data -> events := (type_, data) :: !events)
      ~directory:dir ()
  in
  let info =
    match
      Pty.create registry
        {
          Pty.command = Some "/bin/sh";
          args = [ "-c"; "printf 'hello-pty\\n'; exec cat" ];
          cwd = Some dir;
          title = None;
          env = [];
        }
    with
    | Ok info -> info
    | Error message -> failwith ("pty create: " ^ message)
  in
  assert_true "pty id prefix"
    (String.length info.Pty.id > 4 && String.sub info.id 0 4 = "pty_");
  assert_eq "pty title" ("Terminal " ^ String.sub info.id (String.length info.id - 4) 4)
    info.title;
  assert_eq "pty status" "running" info.status;
  assert_true "pty pid" (info.pid > 0);
  wait_until "pty output" (fun () ->
      match Pty.attach registry info.id ~cursor:None
              ~on_data:(fun _ -> ()) ~on_end:(fun _ -> ()) with
      | Ok attachment ->
          let found = contains attachment.Pty.replay "hello-pty" in
          attachment.detach ();
          found
      | Error _ -> false);
  (* Attach, write, receive live output; cursor replay tails. *)
  let received = Buffer.create 256 in
  let attachment =
    match
      Pty.attach registry info.id ~cursor:(Some (-1))
        ~on_data:(Buffer.add_string received)
        ~on_end:(fun _ -> ())
    with
    | Ok attachment -> attachment
    | Error _ -> failwith "pty attach"
  in
  assert_eq "tail replay empty" "" attachment.replay;
  attachment.activate ();
  attachment.write "ping-123\n";
  wait_until "pty echo" (fun () ->
      Pty.poll registry;
      contains (Buffer.contents received) "ping-123");
  attachment.detach ();
  let updated =
    Pty.update registry info.id ~title:(Some "renamed") ~size:(Some (100, 30))
  in
  assert_true "pty update"
    (match updated with Some info -> info.title = "renamed" | None -> false);
  assert_eq "pty list" "1" (string_of_int (List.length (Pty.list registry)));
  assert_true "pty remove" (Pty.remove registry info.id);
  assert_true "pty gone" (Pty.get registry info.id = None);
  assert_true "pty events"
    (List.exists (fun (type_, _) -> type_ = "pty.created") !events
    && List.exists (fun (type_, _) -> type_ = "pty.deleted") !events);

  (* Exited sessions stay observable with their exit code. *)
  let exited =
    match
      Pty.create registry
        {
          Pty.command = Some "/bin/sh";
          args = [ "-c"; "exit 7" ];
          cwd = Some dir;
          title = Some "short";
          env = [];
        }
    with
    | Ok info -> info
    | Error message -> failwith message
  in
  wait_until "pty exited" (fun () ->
      match Pty.get registry exited.id with
      | Some info -> info.status = "exited" && info.exit_code = Some 7
      | None -> false);
  (match
     Pty.attach registry exited.id ~cursor:None ~on_data:(fun _ -> ())
       ~on_end:(fun _ -> ())
   with
   | Error `Exited -> ()
   | _ -> failwith "attach exited must fail Exited");
  ignore (Pty.remove registry exited.id);

  (* --- persistent PTY registry --- *)
  let persistent = Pty.Persistent.make () in
  (match
     Pty.Persistent.create persistent ~session_id:"ses_1"
       {
         Pty.Persistent.command = Some "/bin/sh";
         args = [ "-c"; "printf 'one\\ntwo\\n'; exec cat" ];
         cwd = Some "/nonexistent-pty-dir";
         title = "bad";
         env = [];
         cols = None;
         rows = None;
       }
   with
   | Error (`Invalid_cwd _) -> ()
   | _ -> failwith "persistent invalid cwd");
  let terminal =
    match
      Pty.Persistent.create persistent ~session_id:"ses_1"
        {
          Pty.Persistent.command = Some "/bin/sh";
          args = [ "-c"; "stty -echo; printf 'one\\ntwo\\n'; exec cat" ];
          cwd = Some dir;
          title = "first";
          env = [];
          cols = Some 40;
          rows = Some 4;
        }
    with
    | Ok info -> info
    | Error _ -> failwith "persistent create"
  in
  let terminal_id = string_field "id" terminal in
  assert_true "persistent id"
    (contains terminal_id "pty_persistent_");
  assert_eq "persistent session" "ses_1" (string_field "sessionID" terminal);
  assert_eq "persistent list" "1"
    (string_of_int
       (List.length (Pty.Persistent.list persistent (Some "ses_1"))));
  assert_eq "persistent list other session" "0"
    (string_of_int
       (List.length (Pty.Persistent.list persistent (Some "ses_2"))));
  (* No controller yet: read is null. *)
  assert_true "persistent read null"
    (Pty.Persistent.read persistent ~session_id:"ses_1" ~lines:None = None);
  wait_until "persistent output" (fun () ->
      match Pty.Persistent.snapshot persistent terminal_id with
      | Some snapshot -> contains (string_field "text" snapshot) "two"
      | None -> false);
  let snapshot =
    Option.get (Pty.Persistent.snapshot persistent terminal_id)
  in
  assert_true "snapshot checkpoint"
    (string_field "checkpoint" snapshot <> "");
  (* Controller attach selects the terminal for read; observer does not. *)
  let seen = Buffer.create 256 in
  let controller =
    match
      Pty.Persistent.attach persistent terminal_id ~cursor:0
        ~attachment_id:"att-1" ~role:Pty.Persistent.Controller
        ~takeover:false
        ~on_event:(function
          | Pty.Persistent.Output { data; _ } -> Buffer.add_string seen data
          | _ -> ())
        ~on_end:(fun () -> ())
    with
    | Ok attachment -> attachment
    | Error _ -> failwith "persistent attach"
  in
  assert_true "controller role" (controller.role = Pty.Persistent.Controller);
  assert_true "replay has output" (contains controller.replay_data "one");
  controller.activate ();
  (match Pty.Persistent.read persistent ~session_id:"ses_1" ~lines:(Some 2) with
   | Some result ->
       let screen = Option.get (Json.find "screen" result) in
       assert_true "read rows" (contains (string_field "text" screen) "two")
   | None -> failwith "persistent read after controller");
  (* Second controller without takeover becomes observer; its input
     is ignored, the controller's input echoes through cat. *)
  let observer =
    match
      Pty.Persistent.attach persistent terminal_id ~cursor:0
        ~attachment_id:"att-2" ~role:Pty.Persistent.Controller
        ~takeover:false ~on_event:(fun _ -> ()) ~on_end:(fun () -> ())
    with
    | Ok attachment -> attachment
    | Error _ -> failwith "persistent observer attach"
  in
  assert_true "observer role" (observer.role = Pty.Persistent.Observer);
  ignore
    (Pty.Persistent.input persistent terminal_id ~attachment_id:"att-2"
       ~cols:40 ~rows:4 "observer-input\n");
  ignore
    (Pty.Persistent.input persistent terminal_id ~attachment_id:"att-1"
       ~cols:40 ~rows:4 "controller-input\n");
  wait_until "controller input echo" (fun () ->
      Pty.Persistent.poll persistent;
      contains (Buffer.contents seen) "controller-input");
  assert_true "observer input ignored"
    (not (contains (Buffer.contents seen) "observer-input"));
  observer.detach ();
  controller.detach ();
  (* Rename / clear user title. *)
  (match Pty.Persistent.rename persistent terminal_id (Some "mine") with
   | Some info -> assert_eq "renamed title" "mine" (string_field "title" info)
   | None -> failwith "persistent rename");
  (match Pty.Persistent.rename persistent terminal_id None with
   | Some info ->
       assert_eq "cleared title" "first" (string_field "title" info)
   | None -> failwith "persistent rename clear");
  assert_true "persistent remove"
    (Pty.Persistent.remove persistent terminal_id);
  assert_true "persistent gone"
    (Pty.Persistent.get persistent terminal_id = None);

  (* --- shell registry --- *)
  let shell_dir = Filename.concat dir "shell-out" in
  let shells =
    Shell_registry.make ~output_dir:shell_dir ~directory:dir ()
  in
  let shell_info =
    match
      Shell_registry.create shells
        {
          Shell_registry.command = "printf 'shell-hello\\n'; printf err >&2";
          cwd = Some dir;
          timeout_ms = None;
          metadata = Json.Object [ ("sessionID", Json.String "ses_1") ];
        }
    with
    | Ok info -> info
    | Error message -> failwith ("shell create: " ^ message)
  in
  assert_true "shell id prefix"
    (String.length shell_info.Shell_registry.id > 3
    && String.sub shell_info.id 0 3 = "sh_");
  wait_until "shell exited" (fun () ->
      match Shell_registry.get shells shell_info.id with
      | Some info -> info.status = "exited" && info.exit = Some 0
      | None -> false);
  assert_eq "shell list running only" "0"
    (string_of_int (List.length (Shell_registry.list shells)));
  (match Shell_registry.output shells shell_info.id ~cursor:None ~limit:(Some 5) with
   | Some page ->
       assert_eq "shell output page" "shell" (string_field "output" page);
       let cursor =
         Option.get (Option.bind (Json.find "cursor" page) Json.as_int)
       in
       (match
          Shell_registry.output shells shell_info.id ~cursor:(Some cursor)
            ~limit:None
        with
        | Some rest ->
            assert_true "shell output rest"
              (contains (string_field "output" rest) "err")
        | None -> failwith "shell output rest")
   | None -> failwith "shell output");
  assert_true "shell remove" (Shell_registry.remove shells shell_info.id);
  assert_true "shell file deleted" (not (Sys.file_exists shell_info.file));
  (* Timeout stops with status timeout. *)
  let slow =
    match
      Shell_registry.create shells
        {
          Shell_registry.command = "sleep 30";
          cwd = Some dir;
          timeout_ms = Some 100;
          metadata = Json.Object [];
        }
    with
    | Ok info -> info
    | Error message -> failwith message
  in
  assert_eq "shell running listed" "1"
    (string_of_int (List.length (Shell_registry.list shells)));
  wait_until "shell timeout" (fun () ->
      match Shell_registry.get shells slow.id with
      | Some info -> info.status = "timeout"
      | None -> false);
  ignore (Shell_registry.remove shells slow.id);

  (* --- server handlers over the registries --- *)
  let state =
    Server_gap.make_state ~directory:dir ~project_id:"proj-test" ()
  in
  let call method_ path ?(headers = []) ?(body = "") () =
    let header_lines =
      List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers
      |> String.concat ""
    in
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\n%scontent-length: %d\r\n\r\n%s"
             method_ path header_lines (String.length body) body)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_gap.handler state) request
  in
  let json_of response =
    match Json.parse response.Http_server.body with
    | Ok value -> value
    | Error e -> failwith (Json.error_to_string e)
  in
  let created =
    call "POST" "/api/pty"
      ~body:
        (Json.to_string
           (Json.Object
              [
                ("command", Json.String "/bin/sh");
                ( "args",
                  Json.Array
                    [ Json.String "-c"; Json.String "printf hi; exec cat" ] );
                ("cwd", Json.String dir);
              ]))
      ()
  in
  assert_eq "handler pty create status" "200"
    (string_of_int created.Http_server.status);
  let created_data = Option.get (Json.find "data" (json_of created)) in
  let handler_pty_id = string_field "id" created_data in
  assert_true "handler pty id" (handler_pty_id <> "");
  (* connectToken requires the custom header. *)
  let refused =
    call "POST" ("/api/pty/" ^ handler_pty_id ^ "/connect-token") ()
  in
  assert_eq "connect token refused" "403"
    (string_of_int refused.Http_server.status);
  let token_response =
    call "POST" ("/api/pty/" ^ handler_pty_id ^ "/connect-token")
      ~headers:[ ("x-opencode-ticket", "1") ] ()
  in
  assert_eq "connect token status" "200"
    (string_of_int token_response.Http_server.status);
  let token_data =
    Option.get (Json.find "data" (json_of token_response))
  in
  assert_true "connect token ticket" (string_field "ticket" token_data <> "");
  let missing = call "GET" "/api/pty/pty_nope" () in
  assert_eq "pty not found status" "404"
    (string_of_int missing.Http_server.status);
  assert_true "pty not found message"
    (contains missing.Http_server.body "PTY session not found: pty_nope");
  ignore (call "DELETE" ("/api/pty/" ^ handler_pty_id) ());
  (* Shell routes. *)
  let shell_created =
    call "POST" "/api/shell"
      ~body:
        (Json.to_string
           (Json.Object
              [
                ("command", Json.String "printf via-handler");
                ("cwd", Json.String dir);
              ]))
      ()
  in
  assert_eq "handler shell create" "200"
    (string_of_int shell_created.Http_server.status);
  let shell_data = Option.get (Json.find "data" (json_of shell_created)) in
  let handler_shell_id = string_field "id" shell_data in
  wait_until "handler shell output" (fun () ->
      let response =
        call "GET" ("/api/shell/" ^ handler_shell_id ^ "/output") ()
      in
      contains response.Http_server.body "via-handler");
  let shell_missing = call "GET" "/api/shell/sh_nope" () in
  assert_eq "shell not found" "404"
    (string_of_int shell_missing.Http_server.status);
  assert_true "shell not found message"
    (contains shell_missing.Http_server.body
       "Shell command not found: sh_nope");
  let shell_removed =
    call "DELETE" ("/api/shell/" ^ handler_shell_id) ()
  in
  assert_eq "shell remove 204" "204"
    (string_of_int shell_removed.Http_server.status);
  let shell_removed_again =
    call "DELETE" ("/api/shell/" ^ handler_shell_id) ()
  in
  assert_eq "shell remove unknown 204" "204"
    (string_of_int shell_removed_again.Http_server.status);
  (* Persistent routes. *)
  let persistent_created =
    call "POST" "/api/experimental/session/ses_9/terminal"
      ~body:
        (Json.to_string
           (Json.Object
              [
                ("command", Json.String "/bin/sh");
                ( "args",
                  Json.Array
                    [ Json.String "-c"; Json.String "printf p; exec cat" ] );
                ("cwd", Json.String dir);
                ("title", Json.String "term");
                ("env", Json.Object []);
              ]))
      ()
  in
  assert_eq "handler persistent create" "200"
    (string_of_int persistent_created.Http_server.status);
  let persistent_data =
    Option.get (Json.find "data" (json_of persistent_created))
  in
  let persistent_id = string_field "id" persistent_data in
  let bad_lines =
    call "GET" "/api/experimental/session/ses_9/terminal/read?lines=0" ()
  in
  assert_eq "persistent read bad lines" "400"
    (string_of_int bad_lines.Http_server.status);
  let read_null =
    call "GET" "/api/experimental/session/ses_9/terminal/read" ()
  in
  assert_true "persistent read null body"
    (contains read_null.Http_server.body "\"data\":null");
  let bad_cwd =
    call "POST" "/api/experimental/session/ses_9/terminal"
      ~body:
        (Json.to_string
           (Json.Object
              [
                ("args", Json.Array []);
                ("cwd", Json.String "/nonexistent-pty-dir");
                ("title", Json.String "x");
                ("env", Json.Object []);
              ]))
      ()
  in
  assert_eq "persistent bad cwd status" "400"
    (string_of_int bad_cwd.Http_server.status);
  assert_true "persistent bad cwd kind"
    (contains bad_cwd.Http_server.body "invalid_cwd");
  ignore
    (call "DELETE"
       ("/api/experimental/persistent-pty/" ^ persistent_id)
       ());

  (* --- websocket connect over a socketpair --- *)
  let ws_registry = Pty.make_registry ~directory:dir () in
  let ws_info =
    match
      Pty.create ws_registry
        {
          Pty.command = Some "/bin/sh";
          args = [ "-c"; "printf 'ws-hello\\n'; exec cat" ];
          cwd = Some dir;
          title = None;
          env = [];
        }
    with
    | Ok info -> info
    | Error message -> failwith message
  in
  wait_until "ws output ready" (fun () ->
      Pty.poll ws_registry;
      match
        Pty.attach ws_registry ws_info.id ~cursor:None
          ~on_data:(fun _ -> ()) ~on_end:(fun _ -> ())
      with
      | Ok attachment ->
          let found = contains attachment.replay "ws-hello" in
          attachment.detach ();
          found
      | Error _ -> false);
  let server_fd, client_fd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf
           "GET /api/pty/%s/connect HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\n\
            Upgrade: websocket\r\nConnection: Upgrade\r\n\
            Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
            Sec-WebSocket-Version: 13\r\n\r\n"
           ws_info.id)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let conn =
    match
      Pty_socket.connect_pty ~registry:ws_registry
        ~tickets:(Pty.Ticket.make ()) ~password:None ~directory:dir request
        ws_info.id server_fd
    with
    | Ok conn -> conn
    | Error response ->
        failwith
          ("ws connect refused: " ^ string_of_int response.Http_server.status)
  in
  Unix.set_nonblock client_fd;
  let wire = Buffer.create 1024 in
  let drain_client () =
    let chunk = Bytes.create 4096 in
    let rec go () =
      match Unix.read client_fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes wire chunk 0 n;
          go ()
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
      | exception _ -> ()
    in
    go ()
  in
  wait_until "ws handshake+replay" (fun () ->
      Pty_socket.tick conn;
      drain_client ();
      let text = Buffer.contents wire in
      contains text "101 Switching Protocols"
      && contains text "ws-hello"
      && contains text "\x00{\"cursor\":");
  (* Send masked input frame; cat echoes it back live. *)
  let payload = "ws-ping\n" in
  let mask = "\x11\x22\x33\x44" in
  let frame =
    let buf = Buffer.create 32 in
    Buffer.add_char buf '\x81';
    Buffer.add_char buf (Char.chr (0x80 lor String.length payload));
    Buffer.add_string buf mask;
    String.iteri
      (fun i c ->
        Buffer.add_char buf
          (Char.chr (Char.code c lxor Char.code mask.[i mod 4])))
      payload;
    Buffer.contents buf
  in
  Http_server.write_all client_fd frame;
  wait_until "ws echo" (fun () ->
      Pty_socket.readable conn;
      Pty_socket.tick conn;
      drain_client ();
      contains (Buffer.contents wire) "ws-ping");
  Pty_socket.close conn;
  Unix.close client_fd;
  ignore (Pty.remove ws_registry ws_info.id);

  print_endline "test_pty ok"
