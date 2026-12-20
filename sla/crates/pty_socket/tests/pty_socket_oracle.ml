(* Differential oracle for lib/pty_socket.ml with stub
   Http_server and Pty modules (scripted surfaces, real
   header/cors/unauthorized/meta/chunks/decode logic) and
   real Websocket + Json. Socket behaviour runs on real
   socketpair fds; the clock is real except keepalive tests
   that rewind last_write. *)

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) s;
  Buffer.contents buf

let checksum s =
  let acc = ref 0 in
  String.iter (fun c -> acc := (!acc + Char.code c) mod 1000003) s;
  !acc

let drain peer =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 65536 in
  let rec go () =
    match Unix.read peer chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        go ()
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
  in
  go ();
  Buffer.contents buf

let pair () =
  let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock b;
  (a, b)

let client_frame ?(fin = true) opcode payload =
  let mask = "\x01\x02\x03\x04" in
  let len = String.length payload in
  let buf = Buffer.create (len + 6) in
  Buffer.add_char buf (Char.chr ((if fin then 0x80 else 0) lor opcode));
  if len < 126 then Buffer.add_char buf (Char.chr (0x80 lor len))
  else begin
    Buffer.add_char buf (Char.chr (0x80 lor 126));
    Buffer.add_char buf (Char.chr (len lsr 8));
    Buffer.add_char buf (Char.chr (len land 0xff))
  end;
  Buffer.add_string buf mask;
  for i = 0 to len - 1 do
    Buffer.add_char buf
      (Char.chr (Char.code payload.[i] lxor Char.code mask.[i mod 4]))
  done;
  Buffer.contents buf

let send peer data =
  let bytes = Bytes.of_string data in
  let rec go off =
    if off < Bytes.length bytes then
      go (off + Unix.write peer bytes off (Bytes.length bytes - off))
  in
  go 0

let render_conn name conn peer =
  let data = drain peer in
  Printf.printf "%s closed=%b close_queued=%b wants=%b peer=%s\n" name
    (Pty_socket.is_closed conn) conn.Pty_socket.close_queued
    (Pty_socket.wants_write conn) (hex_of data)

let render_response name resp =
  let headers =
    String.concat ","
      (List.map (fun (k, v) -> k ^ "=" ^ v) resp.Http_server.headers)
  in
  Printf.printf "%s status=%d headers=[%s] body=%s\n" name resp.status headers
    resp.body

let mk_req ?(headers = []) ?(query = []) () : Http_server.request =
  { method_ = "GET"; path = "/pty"; query; headers; body = "" }

let reset_stubs () =
  Pty.exists := true;
  Pty.Ticket.ok := false;
  Pty.Ticket.consumed := 0;
  Pty.Ticket.last_scope := None;
  Pty.attach_kind := 0;
  Pty.attach_replay := "";
  Pty.attach_cursor := 0;
  Pty.attach_last_cursor := None;
  Pty.pending_data := [];
  Pty.pending_ended := false;
  Pty.written_inputs := [];
  Pty.detach_calls := 0;
  Pty.activate_calls := 0;
  Pty.poll_calls := 0;
  Pty.Persistent.attach_ok := true;
  Pty.Persistent.info := Json.Null;
  Pty.Persistent.role := Pty.Persistent.Controller;
  Pty.Persistent.generation := 0;
  Pty.Persistent.replay_requested := 0;
  Pty.Persistent.replay_available := 0;
  Pty.Persistent.replay_end := 0;
  Pty.Persistent.replay_truncated := false;
  Pty.Persistent.replay_data := "";
  Pty.Persistent.pending_events := [];
  Pty.Persistent.pending_ended := false;
  Pty.Persistent.detach_calls := 0;
  Pty.Persistent.activate_calls := 0;
  Pty.Persistent.input_calls := [];
  Pty.Persistent.control_calls := [];
  Pty.Persistent.poll_calls := 0;
  Pty.random_uuid_value := "uuid-0000";
  Http_server.auth_fact := false;
  Http_server.set_cors_origins []

let ws_key = ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==")

let () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (* --- connection level --- *)
  let fd, peer = pair () in
  let detach_calls = ref 0 in
  let messages = ref [] in
  let tick_calls = ref 0 in
  let conn =
    Pty_socket.make ~fd ~detach:(fun () -> incr detach_calls)
      ~on_message:(fun m -> messages := !messages @ [ m ])
      ~tick:(fun () -> incr tick_calls)
      ~keepalive:None
  in
  Printf.printf "make closed=%b wants=%b\n" (Pty_socket.is_closed conn)
    (Pty_socket.wants_write conn);
  Pty_socket.queue conn "abc";
  Printf.printf "queued wants=%b\n" (Pty_socket.wants_write conn);
  Pty_socket.flush conn;
  render_conn "flush_abc" conn peer;
  (* partial write + queue compaction + close *)
  Unix.setsockopt_int fd Unix.SO_SNDBUF 2048;
  let big = String.make 100000 'x' in
  Pty_socket.queue conn big;
  Pty_socket.flush conn;
  Printf.printf "partial wants=%b closed=%b\n" (Pty_socket.wants_write conn)
    (Pty_socket.is_closed conn);
  Pty_socket.queue conn "ZZ";
  Pty_socket.queue_close conn 1000 "bye";
  Pty_socket.queue_close conn 1001 "ignored";
  let total = ref "" in
  let guard = ref 0 in
  while Pty_socket.wants_write conn && !guard < 1000 do
    incr guard;
    total := !total ^ drain peer;
    Pty_socket.flush conn
  done;
  total := !total ^ drain peer;
  Printf.printf "drained len=%d sum=%d tail=%s closed=%b\n"
    (String.length !total) (checksum !total)
    (hex_of (String.sub !total (String.length !total - 8) 8))
    (Pty_socket.is_closed conn);
  (* tick on closed conn: no tick callback *)
  let ticks_before = !tick_calls in
  Pty_socket.tick conn;
  Printf.printf "tick_closed delta=%d\n" (!tick_calls - ticks_before);
  (* keepalive *)
  let fd2, peer2 = pair () in
  let conn2 =
    Pty_socket.make ~fd:fd2 ~detach:(fun () -> ())
      ~on_message:(fun _ -> ()) ~tick:(fun () -> ())
      ~keepalive:(Some ("{\"type\":\"keepalive\"}", 0.05))
  in
  Pty_socket.tick conn2;
  render_conn "ka_early" conn2 peer2;
  conn2.Pty_socket.last_write <- Unix.gettimeofday () -. 0.06;
  Pty_socket.tick conn2;
  render_conn "ka_fired" conn2 peer2;
  conn2.Pty_socket.last_write <- Unix.gettimeofday () -. 0.06;
  Pty_socket.queue_close conn2 1000 "";
  Pty_socket.tick conn2;
  render_conn "ka_suppressed" conn2 peer2;
  (* readable: text, fragments, ping/pong, close, other, protocol error *)
  let fd3, peer3 = pair () in
  let msgs3 = ref [] in
  let conn3 =
    Pty_socket.make ~fd:fd3 ~detach:(fun () -> ())
      ~on_message:(fun m -> msgs3 := !msgs3 @ [ m ])
      ~tick:(fun () -> ()) ~keepalive:None
  in
  send peer3 (client_frame 1 "hello");
  Pty_socket.readable conn3;
  Printf.printf "msg_text [%s]\n" (String.concat "|" !msgs3);
  send peer3 (client_frame ~fin:false 1 "hel");
  Pty_socket.readable conn3;
  send peer3 (client_frame ~fin:false 0 "lo");
  Pty_socket.readable conn3;
  Printf.printf "msg_frag_pending [%s]\n" (String.concat "|" !msgs3);
  send peer3 (client_frame 0 "!");
  Pty_socket.readable conn3;
  Printf.printf "msg_frag_done [%s]\n" (String.concat "|" !msgs3);
  send peer3 (client_frame 9 "pp");
  Pty_socket.readable conn3;
  Pty_socket.flush conn3;
  render_conn "ping_pong" conn3 peer3;
  send peer3 (client_frame 10 "zz");
  Pty_socket.readable conn3;
  Pty_socket.flush conn3;
  render_conn "pong_noop" conn3 peer3;
  send peer3 (client_frame 3 "x");
  Pty_socket.readable conn3;
  Pty_socket.flush conn3;
  render_conn "other_1002" conn3 peer3;
  send peer3 "\x81\x05hello";
  Pty_socket.readable conn3;
  Pty_socket.flush conn3;
  render_conn "unmasked_1002" conn3 peer3;
  send peer3 (client_frame 8 "\x03\xe9bye");
  Pty_socket.readable conn3;
  Printf.printf "close_echo closed=%b close_queued=%b\n"
    (Pty_socket.is_closed conn3) conn3.Pty_socket.close_queued;
  Pty_socket.flush conn3;
  render_conn "close_echo_flushed" conn3 peer3;
  (* close with empty payload -> 1000 *)
  let fd4, peer4 = pair () in
  let conn4 =
    Pty_socket.make ~fd:fd4 ~detach:(fun () -> ())
      ~on_message:(fun _ -> ()) ~tick:(fun () -> ()) ~keepalive:None
  in
  send peer4 (client_frame 8 "");
  Pty_socket.readable conn4;
  Pty_socket.flush conn4;
  render_conn "close_empty" conn4 peer4;
  (* readable EOF and EAGAIN *)
  let fd5, peer5 = pair () in
  let conn5 =
    Pty_socket.make ~fd:fd5 ~detach:(fun () -> ())
      ~on_message:(fun _ -> ()) ~tick:(fun () -> ()) ~keepalive:None
  in
  Pty_socket.readable conn5;
  Printf.printf "readable_eagain closed=%b\n" (Pty_socket.is_closed conn5);
  Unix.shutdown peer5 Unix.SHUTDOWN_SEND;
  Pty_socket.readable conn5;
  Printf.printf "readable_eof closed=%b\n" (Pty_socket.is_closed conn5);
  (* flush error: peer closed *)
  let fd6, peer6 = pair () in
  let conn6 =
    Pty_socket.make ~fd:fd6 ~detach:(fun () -> ())
      ~on_message:(fun _ -> ()) ~tick:(fun () -> ()) ~keepalive:None
  in
  Unix.close peer6;
  Pty_socket.queue conn6 "data";
  Pty_socket.flush conn6;
  Printf.printf "flush_error closed=%b\n" (Pty_socket.is_closed conn6);
  (* close() detaches and closes fd *)
  let fd7, _peer7 = pair () in
  let detach7 = ref 0 in
  let conn7 =
    Pty_socket.make ~fd:fd7 ~detach:(fun () -> incr detach7)
      ~on_message:(fun _ -> ()) ~tick:(fun () -> ()) ~keepalive:None
  in
  Pty_socket.close conn7;
  let fd_dead =
    match Unix.write fd7 (Bytes.of_string "x") 0 1 with
    | _ -> false
    | exception _ -> true
  in
  Printf.printf "close detach=%d fd_dead=%b\n" !detach7 fd_dead;
  (* --- connect_pty --- *)
  reset_stubs ();
  let fd, peer = pair () in
  let req =
    mk_req
      ~headers:[ ("origin", "http://evil.example"); ("host", "other.example"); ws_key ]
      ()
  in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> render_response "origin_forbidden" resp
   | Ok _ -> Printf.printf "origin_forbidden ok\n");
  ignore peer;
  let origin_case name origin host =
    reset_stubs ();
    Pty.exists := false;
    let fd, _peer = pair () in
    let headers = [ ("origin", origin); ws_key ] in
    let headers = match host with Some h -> ("host", h) :: headers | None -> headers in
    let req = mk_req ~headers () in
    match
      Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
        ~directory:"/work" req "pty1" fd
    with
    | Error resp -> Printf.printf "%s status=%d\n" name resp.status
    | Ok _ -> Printf.printf "%s ok\n" name
  in
  origin_case "origin_same_host" "http://example.com:8080/path" (Some "example.com:8080");
  origin_case "origin_localhost" "http://localhost:3000" (Some "other.example");
  origin_case "origin_tauri" "tauri://localhost" (Some "other.example");
  origin_case "origin_oc" "oc://renderer" (Some "other.example");
  origin_case "origin_opencode" "https://opencode.ai" (Some "other.example");
  origin_case "origin_opencode_sub" "https://foo.bar.opencode.ai" (Some "other.example");
  origin_case "origin_opencode_evil" "https://evilopencode.ai" (Some "other.example");
  origin_case "origin_opencode_us" "https://foo_bar.opencode.ai" (Some "other.example");
  origin_case "origin_noscheme" "example.com" (Some "example.com");
  origin_case "origin_nohost" "http://example.com" None;
  reset_stubs ();
  Http_server.set_cors_origins [ "https://app.example" ];
  Pty.exists := false;
  let fd, _peer = pair () in
  let req =
    mk_req ~headers:[ ("origin", "https://app.example"); ("host", "other.example"); ws_key ] ()
  in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "origin_cors_extra status=%d\n" resp.status
   | Ok _ -> Printf.printf "origin_cors_extra ok\n");
  (* ticket / auth *)
  reset_stubs ();
  let fd, _peer = pair () in
  let req = mk_req ~headers:[ ws_key ] ~query:[ ("ticket", "bad") ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp ->
       Printf.printf "ticket_bad status=%d consumed=%d scope_dir=%s scope_id=%s\n"
         resp.status !Pty.Ticket.consumed
         (match !Pty.Ticket.last_scope with
          | Some s -> Option.value s.directory ~default:"-"
          | None -> "-")
         (match !Pty.Ticket.last_scope with
          | Some s -> Option.value s.pty_id ~default:"-"
          | None -> "-")
   | Ok _ -> Printf.printf "ticket_bad ok\n");
  reset_stubs ();
  let fd, _peer = pair () in
  let req = mk_req ~headers:[ ws_key ] ~query:[ ("ticket", "") ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:(Some "secret")
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> render_response "empty_ticket_unauth" resp
   | Ok _ -> Printf.printf "empty_ticket_unauth ok\n");
  reset_stubs ();
  let fd, _peer = pair () in
  let req =
    mk_req ~headers:[ ws_key; ("sec-fetch-mode", "cors") ] ()
  in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:(Some "secret")
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> render_response "unauth_no_challenge" resp
   | Ok _ -> Printf.printf "unauth_no_challenge ok\n");
  reset_stubs ();
  Pty.Ticket.ok := true;
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] ~query:[ ("ticket", "good") ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:(Some "secret")
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "ticket_ok status=%d\n" resp.status
   | Ok conn ->
       Pty_socket.flush conn;
       render_conn "ticket_ok" conn peer);
  (* 404 / 400 / cursor parsing *)
  reset_stubs ();
  Pty.exists := false;
  let fd, _peer = pair () in
  let req = mk_req ~headers:[ ws_key ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "not_exists status=%d\n" resp.status
   | Ok _ -> Printf.printf "not_exists ok\n");
  reset_stubs ();
  let fd, _peer = pair () in
  let req = mk_req () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "no_key status=%d\n" resp.status
   | Ok _ -> Printf.printf "no_key ok\n");
  let cursor_case name value =
    reset_stubs ();
    let fd, _peer = pair () in
    let req = mk_req ~headers:[ ws_key ] ~query:[ ("cursor", value) ] () in
    match
      Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
        ~directory:"/work" req "pty1" fd
    with
    | Error resp -> Printf.printf "%s status=%d\n" name resp.status
    | Ok _ ->
        Printf.printf "%s cursor=%s\n" name
          (match !Pty.attach_last_cursor with
           | Some n -> string_of_int n
           | None -> "none")
  in
  cursor_case "cursor_neg1" "-1";
  cursor_case "cursor_neg2" "-2";
  cursor_case "cursor_abc" "abc";
  cursor_case "cursor_hex" "0x10";
  cursor_case "cursor_us" "1_0";
  cursor_case "cursor_plus" "+5";
  cursor_case "cursor_space" " 5";
  cursor_case "cursor_empty" "";
  (* attach ok with replay + meta *)
  reset_stubs ();
  Pty.attach_replay := "hello replay";
  Pty.attach_cursor := 42;
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "attach_ok status=%d\n" resp.status
   | Ok conn ->
       Pty_socket.flush conn;
       render_conn "attach_ok" conn peer;
       Printf.printf "attach_ok activated=%d\n" !Pty.activate_calls;
       (* on_message: valid input, invalid utf8 dropped, multibyte ok *)
       send peer (client_frame 1 "input1");
       Pty_socket.readable conn;
       send peer (client_frame 2 "\xff\xfe");
       Pty_socket.readable conn;
       send peer (client_frame 1 "h\xc3\xa9llo");
       Pty_socket.readable conn;
       Printf.printf "attach_inputs [%s]\n"
         (String.concat "|" (List.map hex_of !Pty.written_inputs));
       let polls_before = !Pty.poll_calls in
       Pty_socket.tick conn;
       Printf.printf "attach_tick_polls delta=%d\n" (!Pty.poll_calls - polls_before);
       Pty_socket.close conn;
       Printf.printf "attach_close detach=%d\n" !Pty.detach_calls);
  (* replay chunking *)
  reset_stubs ();
  Pty.attach_replay := String.make 70000 'r';
  Pty.attach_cursor := 7;
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "replay_big status=%d\n" resp.status
   | Ok conn ->
       let total = ref "" in
       let guard = ref 0 in
       while Pty_socket.wants_write conn && !guard < 1000 do
         incr guard;
         total := !total ^ drain peer;
         Pty_socket.flush conn
       done;
       total := !total ^ drain peer;
       Printf.printf "replay_big len=%d sum=%d\n" (String.length !total)
         (checksum !total));
  (* attach errors *)
  let attach_err_case name kind =
    reset_stubs ();
    Pty.attach_kind := kind;
    let fd, peer = pair () in
    let req = mk_req ~headers:[ ws_key ] () in
    match
      Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
        ~directory:"/work" req "pty1" fd
    with
    | Error resp -> Printf.printf "%s status=%d\n" name resp.status
    | Ok conn ->
        Pty_socket.flush conn;
        render_conn name conn peer
  in
  attach_err_case "attach_notfound" 1;
  attach_err_case "attach_exited" 2;
  (* activate delivers pending + end *)
  reset_stubs ();
  Pty.pending_data := [ "live1"; "live2" ];
  Pty.pending_ended := true;
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] () in
  (match
     Pty_socket.connect_pty ~registry:() ~tickets:() ~password:None
       ~directory:"/work" req "pty1" fd
   with
   | Error resp -> Printf.printf "activate_end status=%d\n" resp.status
   | Ok conn ->
       Pty_socket.flush conn;
       render_conn "activate_end" conn peer);
  (* --- connect_persistent --- *)
  let persistent_case name setup query =
    reset_stubs ();
    setup ();
    let fd, peer = pair () in
    let req = mk_req ~headers:[ ws_key ] ~query () in
    match
      Pty_socket.connect_persistent ~registry:() ~tickets:() ~password:None req
        "pty1" fd
    with
    | Error resp -> Printf.printf "%s status=%d\n" name resp.status
    | Ok conn ->
        Pty_socket.flush conn;
        render_conn name conn peer;
        Printf.printf
          "%s cursor=%d aid=%s role=%s takeover=%b activated=%d\n" name
          !Pty.Persistent.last_cursor !Pty.Persistent.last_attachment_id
          (Pty.Persistent.role_string !Pty.Persistent.last_role)
          !Pty.Persistent.last_takeover !Pty.Persistent.activate_calls
  in
  persistent_case "pers_basic"
    (fun () ->
      Pty.Persistent.info :=
        Json.Object
          [
            ("id", Json.String "pty1");
            ( "size",
              Json.Object
                [ ("cols", Json.Number "120"); ("rows", Json.Number "40") ] );
          ];
      Pty.Persistent.generation := 3;
      Pty.Persistent.replay_requested := 0;
      Pty.Persistent.replay_available := 5;
      Pty.Persistent.replay_end := 11;
      Pty.Persistent.replay_truncated := true;
      Pty.Persistent.replay_data := "REPLAY")
    [];
  persistent_case "pers_observer_aid"
    (fun () -> Pty.Persistent.role := Pty.Persistent.Observer)
    [ ("role", "observer"); ("attachment_id", "att-9"); ("takeover", "true"); ("cursor", "5") ];
  persistent_case "pers_cursor_neg" (fun () -> ()) [ ("cursor", "-1") ];
  persistent_case "pers_cursor_abc" (fun () -> ()) [ ("cursor", "abc") ];
  persistent_case "pers_notfound"
    (fun () -> Pty.Persistent.attach_ok := false)
    [];
  persistent_case "pers_events"
    (fun () ->
      Pty.Persistent.pending_events :=
        [
          Pty.Persistent.Output { start = 0; end_ = 3; data = "out" };
          Pty.Persistent.Resized
            { cols = 100; rows = 30; generation = 4; checkpoint = "ckpt" };
          Pty.Persistent.Exited { exit_code = Some 3; final_offset = 99 };
          Pty.Persistent.Exited { exit_code = None; final_offset = 100 };
          Pty.Persistent.Controller_changed
            { attachment_id = None; generation = 5 };
          Pty.Persistent.Controller_changed
            { attachment_id = Some "att-2"; generation = 6 };
          Pty.Persistent.Title_changed "my title";
          Pty.Persistent.Foreground_changed (Some "vim");
          Pty.Persistent.Foreground_changed None;
        ];
      Pty.Persistent.pending_ended := true)
    [];
  (* persistent input handling *)
  reset_stubs ();
  Pty.Persistent.info :=
    Json.Object
      [
        ( "size",
          Json.Object
            [ ("cols", Json.Number "120"); ("rows", Json.Number "40") ] );
      ];
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] ~query:[ ("input_protocol", "1") ] () in
  (match
     Pty_socket.connect_persistent ~registry:() ~tickets:() ~password:None req
       "pty1" fd
   with
   | Error resp -> Printf.printf "pers_framed status=%d\n" resp.status
   | Ok conn ->
       ignore (drain peer);
       send peer (client_frame 2 "\x01\x00\x64\x00\x1eabc");
       Pty_socket.readable conn;
       send peer (client_frame 2 "\x00\x00\x50\x00\x18");
       Pty_socket.readable conn;
       send peer (client_frame 2 "\x02\x00\x64\x00\x1ezz");
       Pty_socket.readable conn;
       send peer (client_frame 2 "\x01\x00\x00\x00\x1ezz");
       Pty_socket.readable conn;
       send peer (client_frame 2 "\x01\x00\x64");
       Pty_socket.readable conn;
       Printf.printf "pers_framed inputs=[%s] controls=[%s]\n"
         (String.concat "|"
            (List.map
               (fun (c, r, d) -> Printf.sprintf "%d,%d,%s" c r (hex_of d))
               !Pty.Persistent.input_calls))
         (String.concat "|"
            (List.map
               (fun (c, r) -> Printf.sprintf "%d,%d" c r)
               !Pty.Persistent.control_calls)));
  reset_stubs ();
  Pty.Persistent.info :=
    Json.Object
      [
        ( "size",
          Json.Object
            [ ("cols", Json.Number "12.5"); ("rows", Json.Number "1e2") ] );
      ];
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] () in
  (match
     Pty_socket.connect_persistent ~registry:() ~tickets:() ~password:None req
       "pty1" fd
   with
   | Error resp -> Printf.printf "pers_unframed status=%d\n" resp.status
   | Ok conn ->
       ignore (drain peer);
       send peer (client_frame 1 "raw input");
       Pty_socket.readable conn;
       Printf.printf "pers_unframed inputs=[%s]\n"
         (String.concat "|"
            (List.map
               (fun (c, r, d) -> Printf.sprintf "%d,%d,%s" c r (hex_of d))
               !Pty.Persistent.input_calls));
       (* keepalive 20s: rewind last_write *)
       conn.Pty_socket.last_write <- Unix.gettimeofday () -. 19.0;
       let polls_before = !Pty.Persistent.poll_calls in
       Pty_socket.tick conn;
       render_conn "pers_ka_19" conn peer;
       conn.Pty_socket.last_write <- Unix.gettimeofday () -. 21.0;
       Pty_socket.tick conn;
       render_conn "pers_ka_21" conn peer;
       Printf.printf "pers_tick_polls delta=%d\n"
         (!Pty.Persistent.poll_calls - polls_before);
       Pty_socket.close conn;
       Printf.printf "pers_close detach=%d\n" !Pty.Persistent.detach_calls);
  reset_stubs ();
  Pty.Persistent.info := Json.Object [];
  let fd, peer = pair () in
  let req = mk_req ~headers:[ ws_key ] () in
  (match
     Pty_socket.connect_persistent ~registry:() ~tickets:() ~password:None req
       "pty1" fd
   with
   | Error resp -> Printf.printf "pers_nosize status=%d\n" resp.status
   | Ok conn ->
       ignore (drain peer);
       send peer (client_frame 1 "x");
       Pty_socket.readable conn;
       Printf.printf "pers_nosize inputs=[%s]\n"
         (String.concat "|"
            (List.map
               (fun (c, r, d) -> Printf.sprintf "%d,%d,%s" c r (hex_of d))
               !Pty.Persistent.input_calls)))
