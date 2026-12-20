(* Server_sse stub: bus/subscription are ids; make_event
   keeps the real envelope construction (including the
   eagerly evaluated default create_event_id and the created
   now_ms) from lib/server_sse.ml; publish/subscribe/poll/
   close are scripted + logged. chunk_frame and
   types_of_request / invalid_types copy the real formulas;
   response_head_for / connected_frame / invalid_types_response
   are scripted texts (their construction is server_sse's
   own differential). *)
type bus = { bus_id : string }
type subscription = { sub_id : string }
type error = Subscriber_overflow of { capacity : int }
           | Encoding_error of { event_id : string; event_type : string }

let heartbeat_interval = 15.0
let heartbeat_frame = ": heartbeat\n\n"

let create_bus ?capacity ?encode ?extensions () =
  ignore (capacity, encode, extensions);
  { bus_id = "bus0" }

let bus_with_id bus_id = { bus_id }

let event_id_queue : string list ref = ref []
let script_event_ids values = event_id_queue := !event_id_queue @ values

let create_event_id () =
  match !event_id_queue with
  | value :: rest ->
      event_id_queue := rest;
      value
  | [] -> "evt_unscripted"

let make_event ?id ?metadata ?location ?durable ~type_ ~data () =
  let opt name = function Some value -> [ (name, value) ] | None -> [] in
  Json.Object
    ([ ("id", Json.String (Option.value id ~default:(create_event_id ()))) ]
    @ (if type_ = "server.connected" then []
       else
         [
           ( "created",
             Json.Number (Int64.to_string (Message.now_ms ())) );
         ])
    @ opt "metadata" metadata
    @ [ ("type", Json.String type_) ]
    @ opt "location" location
    @ [ ("data", data) ]
    @ opt "durable" durable)

let publish bus event =
  Host_log.add
    (Printf.sprintf "bus.publish %s %s" bus.bus_id (Json.to_string event))

let sub_queue : string list ref = ref []
let script_subs values = sub_queue := !sub_queue @ values

let subscribe bus ?types ?scope () =
  ignore scope;
  let sub_id =
    match !sub_queue with
    | value :: rest ->
        sub_queue := rest;
        value
    | [] -> "sub_unscripted"
  in
  Host_log.add
    (Printf.sprintf "sse.subscribe %s types=%s -> %s" bus.bus_id
       (match types with
        | None -> "-"
        | Some types -> String.concat "," types)
       sub_id);
  { sub_id }

let close bus sub =
  Host_log.add (Printf.sprintf "sse.close %s %s" bus.bus_id sub.sub_id)

let poll_queue : (string, error) result option list ref = ref []
let script_poll values = poll_queue := !poll_queue @ values

let poll sub =
  let result =
    match !poll_queue with
    | value :: rest ->
        poll_queue := rest;
        value
    | [] -> None
  in
  Host_log.add
    (Printf.sprintf "sse.poll %s -> %s" sub.sub_id
       (match result with
        | None -> "none"
        | Some (Ok text) -> "ok:" ^ Host_log.esc text
        | Some (Error _) -> "error"));
  result

let types_of_request (request : Http_server.request) =
  let types =
    request.query
    |> List.filter_map (fun (name, value) ->
           if name = "types" then Some value else None)
  in
  match types with [] -> None | _ -> Some types

let invalid_types types =
  List.filter
    (fun type_ ->
      type_ = "server.connected" || not (Protocol.is_event_type type_))
    types

let invalid_response_queue : Http_server.response list ref = ref []
let script_invalid_responses values =
  invalid_response_queue := !invalid_response_queue @ values

let invalid_types_response (request : Http_server.request) =
  Host_log.add
    (Printf.sprintf "sse.invalid_types_response %s %s" request.method_
       request.path);
  match !invalid_response_queue with
  | value :: rest ->
      invalid_response_queue := rest;
      value
  | [] -> { Http_server.status = 400; headers = []; body = "" }

let connected_queue : string list ref = ref []
let script_connected values = connected_queue := !connected_queue @ values

let connected_frame sub =
  Host_log.add (Printf.sprintf "sse.connected_frame %s" sub.sub_id);
  match !connected_queue with
  | value :: rest ->
      connected_queue := rest;
      value
  | [] -> ""

let head_queue : string list ref = ref []
let script_heads values = head_queue := !head_queue @ values

let response_head_for (request : Http_server.request) =
  Host_log.add
    (Printf.sprintf "sse.response_head_for %s %s" request.method_
       request.path);
  match !head_queue with
  | value :: rest ->
      head_queue := rest;
      value
  | [] -> ""

let chunk_frame text =
  Printf.sprintf "%x\r\n%s\r\n" (String.length text) text
