(* PTY websocket connections, 1:1 semantic replica of opencode.
   Mirrors packages/server/src/handlers/pty.ts and
   persistent-pty.ts connect handlers plus pty-socket.ts: one
   ordered outbound queue (replay, cursor meta frame, live output,
   close), inbound frames are terminal input, either side closing
   detaches, persistent sockets get a 20-second keepalive text
   frame so proxies do not drop an idle terminal.

   Connections are driven by the server's select loop: [tick] polls
   the registries and queues live output, [readable] consumes
   inbound frames, [flush] writes what the socket accepts. *)

type connection = {
  fd : Unix.file_descr;
  parser : Websocket.parser;
  mutable out : string;
  mutable out_offset : int;
  mutable closed : bool;
  mutable close_queued : bool;
  detach : unit -> unit;
  on_message : string -> unit;
  tick : unit -> unit;
  keepalive : (string * float) option;
  mutable last_write : float;
  mutable fragment_opcode : Websocket.opcode option;
  mutable fragment_data : string;
}

let queue conn text =
  if conn.out_offset > 0 then begin
    conn.out <-
      String.sub conn.out conn.out_offset
        (String.length conn.out - conn.out_offset)
      ^ text;
    conn.out_offset <- 0
  end
  else conn.out <- conn.out ^ text

let queue_close conn code reason =
  if not conn.close_queued then begin
    conn.close_queued <- true;
    queue conn (Websocket.close_frame ~reason code)
  end

let make ~fd ~detach ~on_message ~tick ~keepalive =
  Unix.set_nonblock fd;
  {
    fd;
    parser = Websocket.make_parser ();
    out = "";
    out_offset = 0;
    closed = false;
    close_queued = false;
    detach;
    on_message;
    tick;
    keepalive;
    last_write = Unix.gettimeofday ();
    fragment_opcode = None;
    fragment_data = "";
  }

let fd conn = conn.fd
let is_closed conn = conn.closed
let wants_write conn = conn.out_offset < String.length conn.out

let flush conn =
  let remaining = String.length conn.out - conn.out_offset in
  if remaining > 0 then
    match
      Unix.write conn.fd (Bytes.of_string conn.out) conn.out_offset remaining
    with
    | n ->
        conn.out_offset <- conn.out_offset + n;
        conn.last_write <- Unix.gettimeofday ();
        if conn.out_offset >= String.length conn.out then begin
          conn.out <- "";
          conn.out_offset <- 0;
          if conn.close_queued then conn.closed <- true
        end
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
    | exception _ -> conn.closed <- true

let tick conn =
  if not conn.closed then begin
    conn.tick ();
    (match conn.keepalive with
     | Some (frame, interval)
       when Unix.gettimeofday () -. conn.last_write >= interval
            && not conn.close_queued ->
         queue conn (Websocket.text_frame frame);
         conn.last_write <- Unix.gettimeofday ()
     | _ -> ());
    flush conn
  end

let handle_frame conn frame =
  let open Websocket in
  match frame.opcode with
  | Ping -> queue conn (pong_frame frame.payload)
  | Pong -> ()
  | Close ->
      queue_close conn
        (Option.value (close_code frame.payload) ~default:1000)
        "";
      conn.closed <- conn.out_offset >= String.length conn.out
  | Text | Binary ->
      if frame.fin then conn.on_message frame.payload
      else begin
        conn.fragment_opcode <- Some frame.opcode;
        conn.fragment_data <- frame.payload
      end
  | Continuation ->
      conn.fragment_data <- conn.fragment_data ^ frame.payload;
      if frame.fin then begin
        let data = conn.fragment_data in
        conn.fragment_opcode <- None;
        conn.fragment_data <- "";
        conn.on_message data
      end
  | Other _ -> queue_close conn 1002 ""

let readable conn =
  let chunk = Bytes.create 65536 in
  match Unix.read conn.fd chunk 0 (Bytes.length chunk) with
  | 0 -> conn.closed <- true
  | n -> (
      match Websocket.feed conn.parser (Bytes.sub_string chunk 0 n) with
      | Websocket.Frames frames -> List.iter (handle_frame conn) frames
      | Websocket.Protocol_error _ -> queue_close conn 1002 "")
  | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
  | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
  | exception _ -> conn.closed <- true

let close conn =
  (try conn.detach () with _ -> ());
  try Unix.close conn.fd with _ -> ()

(* --- connect handlers --- *)

let origin_allowed request =
  match Http_server.header request "origin" with
  | None -> true
  | Some origin when Http_server.cors_origin_allowed origin -> true
  | Some origin -> (
      match Http_server.header request "host" with
      | None -> false
      | Some host ->
          let strip_scheme value =
            match String.index_opt value '/' with
            | Some i
              when i + 2 < String.length value
                   && String.sub value (i + 1) 2 = "//" ->
                String.sub value (i + 3) (String.length value - i - 3)
            | _ -> value
          in
          let authority = strip_scheme origin in
          let authority =
            match String.index_opt authority '/' with
            | Some i -> String.sub authority 0 i
            | None -> authority
          in
          authority = host)

let empty_response status =
  { Http_server.status; headers = []; body = "" }

(* Ordinary PTY connect (handlers/pty.ts): origin check, ticket or
   server auth, existence 404 before upgrade, cursor replay in
   64KiB chunks, 0x00 cursor meta frame, then live output; exited
   or vanished sessions close 4404 after upgrade. *)
let connect_pty ~registry ~tickets ~password ~directory request pty_id fd =
  if not (origin_allowed request) then Error (empty_response 403)
  else
    let ticket = match Http_server.query_param request "ticket" with Some "" -> None | ticket -> ticket in
    let ticket_ok =
      match ticket with
      | Some ticket ->
          Pty.Ticket.consume tickets
            (Pty.Ticket.scope ~directory pty_id)
            ticket
      | None -> false
    in
    if ticket <> None && not ticket_ok then Error (empty_response 403)
    else if
      ticket = None
      && not (Http_server.authorized ?password request)
    then Error (Http_server.unauthorized request)
    else if Pty.get registry pty_id = None then
      Error (empty_response 404)
    else
      match Http_server.header request "sec-websocket-key" with
      | None -> Error (empty_response 400)
      | Some key ->
          let cursor =
            match Http_server.query_param request "cursor" with
            | None -> None
            | Some text -> (
                match int_of_string_opt text with
                | Some value when value >= -1 -> Some value
                | _ -> None)
          in
          Http_server.write_all fd (Websocket.handshake_response key);
          let outbox = ref [] in
          let attachment_ref = ref None in
          let conn_ref = ref None in
          let enqueue frame =
            match !conn_ref with
            | Some conn -> queue conn frame
            | None -> outbox := !outbox @ [ frame ]
          in
          let attachment =
            Pty.attach registry pty_id ~cursor
              ~on_data:(fun chunk -> enqueue (Websocket.text_frame chunk))
              ~on_end:(fun _ ->
                match !conn_ref with
                | Some conn -> queue_close conn 1000 ""
                | None -> ())
          in
          let detach =
            match attachment with
            | Ok attachment ->
                attachment_ref := Some attachment;
                List.iter
                  (fun chunk -> enqueue (Websocket.text_frame chunk))
                  (Pty.chunks attachment.Pty.replay);
                enqueue
                  (Websocket.binary_frame (Pty.meta_frame attachment.cursor));
                attachment.detach
            | Error `Not_found ->
                enqueue (Websocket.close_frame ~reason:"session not found" 4404);
                fun () -> ()
            | Error `Exited ->
                enqueue (Websocket.close_frame ~reason:"session exited" 4404);
                fun () -> ()
          in
          let conn =
            make ~fd ~detach
              ~on_message:(fun message ->
                match (!attachment_ref, Pty.decode_input message) with
                | Some attachment, Some data -> attachment.Pty.write data
                | _ -> ())
              ~tick:(fun () -> Pty.poll registry)
              ~keepalive:None
          in
          conn_ref := Some conn;
          List.iter (queue conn) !outbox;
          (match attachment with
           | Ok attachment -> attachment.Pty.activate ()
           | Error _ -> conn.close_queued <- true);
          Ok conn

let persistent_event_frame = function
  | Pty.Persistent.Output { data; _ } -> Websocket.binary_frame data
  | Pty.Persistent.Resized { cols; rows; generation; checkpoint } ->
      Websocket.text_frame
        (Json.to_string
           (Json.Object
              [
                ("type", Json.String "resized");
                ("cols", Json.Number (string_of_int cols));
                ("rows", Json.Number (string_of_int rows));
                ("generation", Json.Number (string_of_int generation));
                ( "checkpoint",
                  Json.String (Websocket.base64_encode checkpoint) );
              ]))
  | Pty.Persistent.Exited { exit_code; final_offset } ->
      Websocket.text_frame
        (Json.to_string
           (Json.Object
              ([
                 ("type", Json.String "exited");
                 ("finalOffset", Json.Number (string_of_int final_offset));
               ]
              @
              match exit_code with
              | Some code ->
                  [ ("exitCode", Json.Number (string_of_int code)) ]
              | None -> [])))
  | Pty.Persistent.Controller_changed { attachment_id; generation } ->
      Websocket.text_frame
        (Json.to_string
           (Json.Object
              [
                ("type", Json.String "controller_changed");
                ( "attachmentID",
                  match attachment_id with
                  | Some id -> Json.String id
                  | None -> Json.Null );
                ("generation", Json.Number (string_of_int generation));
              ]))
  | Pty.Persistent.Title_changed title ->
      Websocket.text_frame
        (Json.to_string
           (Json.Object
              [
                ("type", Json.String "title_changed");
                ("title", Json.String title);
              ]))
  | Pty.Persistent.Foreground_changed process ->
      Websocket.text_frame
        (Json.to_string
           (Json.Object
              [
                ("type", Json.String "foreground_process_changed");
                ( "process",
                  match process with
                  | Some name -> Json.String name
                  | None -> Json.Null );
              ]))

(* Persistent PTY connect (handlers/persistent-pty.ts): cursor /
   role / takeover / attachment_id / input_protocol query, attached
   + replay + replay_complete frames, framed input (type byte +
   big-endian cols/rows) when input_protocol=1, 20s keepalive. *)
let connect_persistent ~registry ~tickets ~password request pty_id fd =
  if not (origin_allowed request) then Error (empty_response 403)
  else
    let ticket = match Http_server.query_param request "ticket" with Some "" -> None | ticket -> ticket in
    let ticket_ok =
      match ticket with
      | Some ticket ->
          Pty.Ticket.consume tickets (Pty.Ticket.scope pty_id) ticket
      | None -> false
    in
    if ticket <> None && not ticket_ok then Error (empty_response 403)
    else if ticket = None && not (Http_server.authorized ?password request)
    then Error (Http_server.unauthorized request)
    else
      let cursor =
        match Http_server.query_param request "cursor" with
        | None -> Some 0
        | Some text -> (
            match int_of_string_opt text with
            | Some value when value >= 0 -> Some value
            | _ -> None)
      in
      match cursor with
      | None -> Error (empty_response 400)
      | Some cursor -> (
          match Http_server.header request "sec-websocket-key" with
          | None -> Error (empty_response 400)
          | Some key ->
              let role =
                if Http_server.query_param request "role" = Some "observer"
                then Pty.Persistent.Observer
                else Pty.Persistent.Controller
              in
              let framed_input =
                Http_server.query_param request "input_protocol" = Some "1"
              in
              let attachment_id =
                Option.value
                  (Http_server.query_param request "attachment_id")
                  ~default:(Pty.random_uuid ())
              in
              let takeover =
                Http_server.query_param request "takeover" = Some "true"
              in
              Http_server.write_all fd (Websocket.handshake_response key);
              let outbox = ref [] in
              let conn_ref = ref None in
              let enqueue frame =
                match !conn_ref with
                | Some conn -> queue conn frame
                | None -> outbox := !outbox @ [ frame ]
              in
              let attachment =
                Pty.Persistent.attach registry pty_id ~cursor ~attachment_id
                  ~role ~takeover
                  ~on_event:(fun event ->
                    enqueue (persistent_event_frame event))
                  ~on_end:(fun () ->
                    match !conn_ref with
                    | Some conn -> queue_close conn 1000 ""
                    | None -> ())
              in
              let size_of info =
                match Json.find "size" info with
                | Some size ->
                    ( Option.value
                        (Option.bind (Json.find "cols" size) Json.as_int)
                        ~default:80,
                      Option.value
                        (Option.bind (Json.find "rows" size) Json.as_int)
                        ~default:24 )
                | None -> (80, 24)
              in
              let detach, on_message =
                match attachment with
                | Ok attachment ->
                    enqueue
                      (Websocket.text_frame
                         (Json.to_string
                            (Json.Object
                               [
                                 ("type", Json.String "attached");
                                 ( "attachmentID",
                                   Json.String attachment_id );
                                 ( "inputProtocol",
                                   Json.Number
                                     (if framed_input then "1" else "0") );
                                 ("info", attachment.Pty.Persistent.info);
                                 ( "role",
                                   Json.String
                                     (Pty.Persistent.role_string
                                        attachment.role) );
                                 ( "generation",
                                   Json.Number
                                     (string_of_int attachment.generation) );
                                 ( "replay",
                                   Json.Object
                                     [
                                       ( "requestedOffset",
                                         Json.Number
                                           (string_of_int
                                              attachment.replay_requested) );
                                       ( "availableOffset",
                                         Json.Number
                                           (string_of_int
                                              attachment.replay_available) );
                                       ( "endOffset",
                                         Json.Number
                                           (string_of_int
                                              attachment.replay_end) );
                                       ( "truncated",
                                         Json.Bool
                                           attachment.replay_truncated );
                                     ] );
                               ])));
                    if attachment.replay_data <> "" then
                      enqueue (Websocket.binary_frame attachment.replay_data);
                    enqueue
                      (Websocket.text_frame
                         (Json.to_string
                            (Json.Object
                               [
                                 ("type", Json.String "replay_complete");
                                 ( "endOffset",
                                   Json.Number
                                     (string_of_int attachment.replay_end) );
                               ])));
                    let cols, rows = size_of attachment.info in
                    ( attachment.detach,
                      fun message ->
                        if not framed_input then
                          ignore
                            (Pty.Persistent.input registry pty_id
                               ~attachment_id ~cols ~rows message)
                        else if String.length message >= 5 then begin
                          let type_ = Char.code message.[0] in
                          let cols =
                            (Char.code message.[1] lsl 8)
                            lor Char.code message.[2]
                          in
                          let rows =
                            (Char.code message.[3] lsl 8)
                            lor Char.code message.[4]
                          in
                          if (type_ = 0 || type_ = 1) && cols > 0 && rows > 0
                          then
                            if type_ = 0 then
                              ignore
                                (Pty.Persistent.control registry pty_id
                                   ~attachment_id ~cols ~rows)
                            else
                              ignore
                                (Pty.Persistent.input registry pty_id
                                   ~attachment_id ~cols ~rows
                                   (String.sub message 5
                                      (String.length message - 5)))
                        end )
                | Error `Not_found ->
                    enqueue
                      (Websocket.close_frame ~reason:"terminal unavailable"
                         4404);
                    ((fun () -> ()), fun _ -> ())
              in
              let conn =
                make ~fd ~detach ~on_message
                  ~tick:(fun () -> Pty.Persistent.poll registry)
                  ~keepalive:
                    (Some
                       ( Json.to_string
                           (Json.Object
                              [ ("type", Json.String "keepalive") ]),
                         20.0 ))
              in
              conn_ref := Some conn;
              List.iter (queue conn) !outbox;
              (match attachment with
               | Ok attachment -> attachment.Pty.Persistent.activate ()
               | Error _ -> conn.close_queued <- true);
              Ok conn)
