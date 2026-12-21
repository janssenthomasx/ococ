(* Face: Pty_socket scripted connections. *)
type conn = { fd : Unix.file_descr; detach : unit -> unit; on_message : string -> unit; mutable out : string list; mutable close_queued : bool }
let queue conn text = conn.out <- conn.out @ [ text ]
let queue_close conn code reason =
  if not conn.close_queued then begin
    conn.close_queued <- true;
    queue conn (Websocket.close_frame ~reason code)
  end
let make ~fd ~detach ~on_message ~tick:_ ~keepalive:_ = { fd; detach; on_message; out = []; close_queued = false }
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
            | Some i when i + 2 < String.length value && String.sub value (i + 1) 2 = "//" -> String.sub value (i + 3) (String.length value - i - 3)
            | _ -> value in
          let authority = strip_scheme origin in
          let authority = match String.index_opt authority '/' with Some i -> String.sub authority 0 i | None -> authority in
          authority = host)
let empty_response status = { Http_server.status; headers = []; body = "" }
let connect_pty ~registry ~tickets ~password ~directory:_ request pty_id fd =
  if not (origin_allowed request) then Error (empty_response 403)
  else
    let ticket = match Http_server.query_param request "ticket" with Some "" -> None | ticket -> ticket in
    let ticket_ok = match ticket with Some t -> Pty.Ticket.consume tickets (Pty.Ticket.scope pty_id) t | None -> false in
    if not ticket_ok && not (Http_server.authorized ?password request) then Error (Http_server.unauthorized request)
    else if Pty.get registry pty_id = None then Error (empty_response 404)
    else Ok (make ~fd ~detach:(fun () -> ()) ~on_message:(fun _ -> ()) ~tick:(fun () -> ()) ~keepalive:None)
let connect_persistent ~registry ~tickets ~password request pty_id fd =
  if not (origin_allowed request) then Error (empty_response 403)
  else
    let ticket = match Http_server.query_param request "ticket" with Some "" -> None | ticket -> ticket in
    let ticket_ok = match ticket with Some t -> Pty.Ticket.consume tickets (Pty.Ticket.scope pty_id) t | None -> false in
    if not ticket_ok && not (Http_server.authorized ?password request) then Error (Http_server.unauthorized request)
    else if Pty.Persistent.get registry pty_id = None then Error (empty_response 404)
    else Ok (make ~fd ~detach:(fun () -> ()) ~on_message:(fun _ -> ()) ~tick:(fun () -> ()) ~keepalive:None)
