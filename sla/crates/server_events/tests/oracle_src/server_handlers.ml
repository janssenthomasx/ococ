(* Server_handlers stub: context record (the fields
   server_events reads), scripted handler answers, mutation
   lock log, scripted session-log replay/frames. *)
type context = {
  store : Session_store.t;
  directory : string;
  project_id : string;
  version : string;
  deep : Session_deep.state;
}

let with_mutation_lock f =
  Host_log.add "handlers.with_mutation_lock enter";
  let result = f () in
  Host_log.add "handlers.with_mutation_lock exit";
  result

let handler_queue : Http_server.response option list ref = ref []
let script_handlers values = handler_queue := !handler_queue @ values

let handler ctx request route params =
  ignore ctx;
  let result =
    match !handler_queue with
    | value :: rest ->
        handler_queue := rest;
        value
    | [] -> None
  in
  Host_log.add
    (Printf.sprintf "handlers.handler op=%s %s %s params=%s body=%s -> %s"
       route.Protocol.operation request.Http_server.method_
       request.Http_server.path
       (String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ v) params))
       (Host_log.esc request.Http_server.body)
       (match result with
        | None -> "none"
        | Some response -> string_of_int response.Http_server.status));
  result

let replay_queue :
    (Sqlite_store.durable_event list * int option) list ref =
  ref []

let script_replays values = replay_queue := !replay_queue @ values

let session_log_replay session_id after =
  let events, watermark =
    match !replay_queue with
    | value :: rest ->
        replay_queue := rest;
        value
    | [] -> ([], None)
  in
  Host_log.add
    (Printf.sprintf "handlers.session_log_replay %s after=%d -> %d watermark=%s"
       session_id after (List.length events)
       (match watermark with None -> "-" | Some seq -> string_of_int seq));
  (events, watermark)

let frame_queue : string list ref = ref []
let script_frames values = frame_queue := !frame_queue @ values

let session_log_frame session_id event =
  let result =
    match !frame_queue with
    | value :: rest ->
        frame_queue := rest;
        value
    | [] -> ""
  in
  Host_log.add
    (Printf.sprintf "handlers.session_log_frame %s seq=%d -> %s" session_id
       event.Sqlite_store.seq (Host_log.esc result));
  result

let synced_queue : string list ref = ref []
let script_synced values = synced_queue := !synced_queue @ values

let session_log_synced_frame session_id watermark =
  let result =
    match !synced_queue with
    | value :: rest ->
        synced_queue := rest;
        value
    | [] -> ""
  in
  Host_log.add
    (Printf.sprintf "handlers.session_log_synced %s watermark=%s -> %s"
       session_id
       (match watermark with None -> "-" | Some seq -> string_of_int seq)
       (Host_log.esc result));
  result
