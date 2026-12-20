(* Pty_socket stub: connection id + real fd, scripted
   closed/wants_write, logged readable/tick/close. *)
type t = {
  conn_id : string;
  conn_fd : Unix.file_descr;
  mutable closed : bool;
  mutable wants : bool;
}

let make conn_id conn_fd = { conn_id; conn_fd; closed = false; wants = false }
let fd conn = conn.conn_fd
let is_closed conn = conn.closed
let wants_write conn = conn.wants

let readable conn =
  Host_log.add (Printf.sprintf "pty.readable %s" conn.conn_id)

let tick conn = Host_log.add (Printf.sprintf "pty.tick %s" conn.conn_id)

let close conn =
  Host_log.add (Printf.sprintf "pty.close %s" conn.conn_id);
  conn.closed <- true
