(* Server_gap stub: scripted durable recording, push watch
   log, db presence, registry drain, socket connect and
   automation scheduler start. *)
type state = { state_id : string }

let default_state = { state_id = "gap0" }

let record_queue : Sqlite_store.durable_event option list ref = ref []
let script_records values = record_queue := !record_queue @ values

let record_durable_event state ~type_ ~data =
  let result =
    match !record_queue with
    | value :: rest ->
        record_queue := rest;
        value
    | [] -> None
  in
  Host_log.add
    (Printf.sprintf "gap.record %s type=%s data=%s -> %s" state.state_id
       type_ (Json.to_string data)
       (match result with
        | None -> "none"
        | Some event -> string_of_int event.Sqlite_store.seq));
  result

let push_watch state event =
  Host_log.add
    (Printf.sprintf "gap.push_watch %s %s" state.state_id
       (Push_sender.to_log event))

let db_queue : Sqlite_store.t option list ref = ref []
let script_dbs values = db_queue := !db_queue @ values

let db_of state =
  let result =
    match !db_queue with
    | value :: rest ->
        db_queue := rest;
        value
    | [] -> None
  in
  Host_log.add
    (Printf.sprintf "gap.db_of %s -> %s" state.state_id
       (match result with
        | None -> "none"
        | Some db -> db.Sqlite_store.db_id));
  result

let automation_start_scheduler state ~should_stop =
  ignore should_stop;
  Host_log.add
    (Printf.sprintf "gap.automation_start %s" state.state_id)

let poll_registries state =
  Host_log.add (Printf.sprintf "gap.poll_registries %s" state.state_id)

let drain_queue : (string * Json.t * string option) list list ref = ref []
let script_drains values = drain_queue := !drain_queue @ values

let drain_events_with_id state =
  let result =
    match !drain_queue with
    | value :: rest ->
        drain_queue := rest;
        value
    | [] -> []
  in
  Host_log.add
    (Printf.sprintf "gap.drain %s -> %d" state.state_id
       (List.length result));
  result

let socket_queue :
    (Pty_socket.t, Http_server.response) result option list ref =
  ref []

let script_sockets values = socket_queue := !socket_queue @ values

let socket_connect state ~password request route params fd =
  ignore fd;
  let result =
    match !socket_queue with
    | value :: rest ->
        socket_queue := rest;
        value
    | [] -> None
  in
  Host_log.add
    (Printf.sprintf "gap.socket_connect %s pw=%s %s %s op=%s params=%s -> %s"
       state.state_id
       (match password with None -> "-" | Some _ -> "set")
       request.Http_server.method_ request.Http_server.path
       route.Protocol.operation
       (String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ v) params))
       (match result with
        | None -> "none"
        | Some (Ok conn) -> "ok:" ^ conn.Pty_socket.conn_id
        | Some (Error response) ->
            "error:" ^ string_of_int response.Http_server.status));
  result
