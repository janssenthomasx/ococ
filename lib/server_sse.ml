(* Server SSE long-lived event stream, 1:1 semantic replica of
   opencode. Mirrors packages/server/src/handlers/event.ts and
   packages/server/src/event-feed.ts over the protocol contract in
   packages/protocol/src/groups/event.ts:

   - GET /api/event (event.subscribe) answers a text/event-stream
     whose first frame is server.connected with data.stream set to
     the subscription's random UUID, followed by the subscription's
     events, merged with a ": heartbeat\n\n" frame every 15 seconds
     (haltStrategy "left": the heartbeat ends with the stream).
   - Frames are "data: <json>\n\n" (EventFeed.frame).
   - The optional types query keeps only events of those types, plus
     the initial server.connected. When omitted (or empty) all events
     are sent. Valid types are the protocol event types plus the open
     rpc. prefix.
   - Only public events reach the feed (isOpenCodeEvent): types in
     Protocol.event_types or rpc.*; anything else published on the
     bus is dropped, exactly like EventFeed.publish.
   - Each subscriber queue is bounded (SubscriberCapacity 4096,
     Queue.dropping in the original): a slow consumer that lets the
     queue fill fails its stream with SubscriberOverflow and is
     removed; other subscribers are unaffected. Events during
     disconnection are missed (volatile by contract).
   - An encoding failure of a public event fails every subscriber
     stream (EventFeed.fail); extension events (Extension.open/send)
     bypass the types filter, and an extension event that cannot be
     encoded is dropped without failing the stream.
   - Response headers: content-type text/event-stream,
     Cache-Control no-cache, no-transform, X-Accel-Buffering no,
     X-Content-Type-Options nosniff.

   Http_server.handler returns a whole response, so it cannot carry
   the long-lived stream; [serve]/[serve_fd] here own the accept
   loop, intercept event.subscribe, and mount Server_handlers for
   every other operation (auth, routing, 404/405 and the error
   envelope stay Http_server.handle's). *)

let subscriber_capacity = 4096
let heartbeat_interval = 15.0
let heartbeat_frame = Http_server.heartbeat_frame

type error =
  | Subscriber_overflow of { capacity : int }
  | Encoding_error of { event_id : string; event_type : string }

let error_to_string = function
  | Subscriber_overflow { capacity } ->
      Printf.sprintf "EventFeed.SubscriberOverflow (capacity %d)" capacity
  | Encoding_error { event_id; event_type } ->
      Printf.sprintf "EventFeed.EncodingError (eventID %s, eventType %s)"
        event_id event_type

(* --- event construction --- *)

let create_event_id () = "evt_" ^ Message.Identifier.ascending ()

let make_event ?id ?metadata ?location ?durable ~type_ ~data () =
  (* PayloadBase: created (ms) is required on every event except
     the server.connected handshake frame. *)
  let fields =
    [
      ("id", Json.String (Option.value id ~default:(create_event_id ())));
      ("type", Json.String type_);
    ]
    @ (if type_ = "server.connected" then []
       else
         [
           ( "created",
             Json.Number (Int64.to_string (Message.now_ms ())) );
         ])
    @ [ ("data", data) ]
    @ (match durable with
      | Some durable -> [ ("durable", durable) ]
      | None -> [])
  in
  let fields =
    match metadata with
    | Some metadata -> fields @ [ ("metadata", metadata) ]
    | None -> fields
  in
  let fields =
    match location with
    | Some location -> fields @ [ ("location", location) ]
    | None -> fields
  in
  Json.Object fields

let event_type event =
  match Json.find "type" event with
  | Some (Json.String type_) -> Some type_
  | _ -> None

let event_id event =
  match Json.find "id" event with
  | Some (Json.String id) -> id
  | _ -> ""

let is_public_event event =
  match event_type event with
  | Some type_ -> Protocol.is_event_type type_
  | None -> false

let frame event = Http_server.event_frame event

let random_uuid () =
  let hex = "0123456789abcdef" in
  let buf = Buffer.create 36 in
  for i = 0 to 35 do
    match i with
    | 8 | 13 | 18 | 23 -> Buffer.add_char buf '-'
    | 14 -> Buffer.add_char buf '4'
    | 19 ->
        Buffer.add_char buf hex.[8 + Random.int 4]
    | _ -> Buffer.add_char buf hex.[Random.int 16]
  done;
  Buffer.contents buf

(* --- event bus / feed --- *)

type subscription = {
  id : string;
  types : string list option;
  (* Ambient Location scope (bus.ts local()): None is the global
     event.subscribe feed across all locations; Some restricts
     delivery to that location plus broadcasts. *)
  scope : Bus.Routing.location option;
  queue : string Queue.t;
  mutable failure : error option;
  mutable closed : bool;
}

type extension = {
  open_ : string -> (Json.t -> unit) -> unit;
}

type bus = {
  capacity : int;
  encode : Json.t -> string;
  extensions : extension list;
  routing : Bus.Routing.t;
  mutable subscribers : subscription list;
}

let create_bus ?(capacity = subscriber_capacity) ?(encode = frame)
    ?(extensions = []) () =
  {
    capacity;
    encode;
    extensions;
    routing = Bus.Routing.create ();
    subscribers = [];
  }

let seed_session bus session_id location =
  Bus.Routing.seed bus.routing session_id location

let subscriber_count bus = List.length bus.subscribers

let remove_subscriber bus sub =
  bus.subscribers <-
    List.filter (fun other -> other != sub) bus.subscribers

let fail_all bus error =
  let current = bus.subscribers in
  bus.subscribers <- [];
  List.iter (fun sub -> if sub.failure = None then sub.failure <- Some error)
    current

(* Queue.offerUnsafe on a dropping queue: false when full, which
   removes the subscriber and fails its stream. *)
let offer bus sub encoded =
  if sub.closed || sub.failure <> None then ()
  else if Queue.length sub.queue >= bus.capacity then begin
    remove_subscriber bus sub;
    sub.failure <- Some (Subscriber_overflow { capacity = bus.capacity })
  end
  else Queue.add encoded sub.queue

let publish bus event =
  (* Routing snapshot + ownership transition run for every bus
     event, public or not (bus.ts prepareRoutes); scoped
     subscribers filter on the snapshot, global ones see all. *)
  let scopes =
    match event_type event with
    | Some type_ ->
        let data =
          Option.value (Json.find "data" event) ~default:Json.Null
        in
        let location =
          Option.bind (Json.find "location" event)
            Bus.Routing.location_of_json
        in
        Bus.Routing.route ?location bus.routing ~type_ data
    | None -> [ None ]
  in
  if is_public_event event then begin
    let encoded = ref None in
    let failed = ref false in
    List.iter
      (fun sub ->
        if
          (not !failed)
          && Bus.Routing.scope_matches scopes sub.scope
        then
          match sub.types with
          | Some types
            when not (List.mem (Option.get (event_type event)) types) ->
              ()
          | _ -> (
              match !encoded with
              | Some text -> offer bus sub text
              | None -> (
                  match bus.encode event with
                  | text ->
                      encoded := Some text;
                      offer bus sub text
                  | exception _ ->
                      failed := true;
                      fail_all bus
                        (Encoding_error
                           {
                             event_id = event_id event;
                             event_type =
                               Option.value (event_type event) ~default:"";
                           }))))
      bus.subscribers
  end

let subscribe bus ?types ?scope () =
  let types =
    match types with
    | None | Some [] -> None
    | Some types -> Some types
  in
  let sub =
    {
      id = random_uuid ();
      types;
      scope;
      queue = Queue.create ();
      failure = None;
      closed = false;
    }
  in
  bus.subscribers <- bus.subscribers @ [ sub ];
  (* Extensions open once per stream; a failed open only loses that
     extension's events for this stream, and send reaches the stream
     whatever its types until it closes. *)
  let send event =
    if List.exists (fun other -> other == sub) bus.subscribers then
      match bus.encode event with
      | text -> offer bus sub text
      | exception _ -> ()
  in
  List.iter
    (fun extension -> try extension.open_ sub.id send with _ -> ())
    bus.extensions;
  sub

let subscription_id sub = sub.id

let close bus sub =
  sub.closed <- true;
  remove_subscriber bus sub

(* Next queued frame, [None] when nothing is pending yet. A failed
   stream reports its error once its queued frames are drained, like
   Stream.fromQueue failing after the buffered items. *)
let poll sub =
  if not (Queue.is_empty sub.queue) then Some (Ok (Queue.pop sub.queue))
  else
    match sub.failure with
    | Some error -> Some (Error error)
    | None -> None

let pending sub = Queue.length sub.queue
let failure sub = sub.failure

(* --- types query --- *)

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

(* Effect Schema query decode error for the types enum: the
   message is the truncated expected-union rendering. *)
let invalid_types_response request =
  let response =
    Http_server.json_response ~status:400
      (Json.Object
         [
           ("_tag", Json.String "InvalidRequestError");
           ("message", Json.String "Expected \"location.shutdown\" | \"models-dev.refreshed\" | \"credential.updated\" | \"credential.switched\" | \"integration.updated\" | \"provider.updated\" | \"model.updated\" | \"agent.updated\" | \"session.created\" | \"session.agent.selected\" | \"session.model.selected\" | \"session.moved\" | \"session.renamed\" | \"session.metadata.updated\" | \"session.permissions\" | \"session.viewed\" | \"session.archived\" | \"session.unarchived\" | \"session.usage.updated\" | \"session.deleted\" | \"session.forked\" | \"session.inbox.delivered\" | \"session.inbox.enqueued\" | \"session.inbox.cancelled\" | \"session.inbox.delivery.changed\" | \"session.execution.started\" | \"session.execution.succeeded\" | \"session.execution.failed\" | \"session.execution.interrupted\" | \"session.instructions.updated\" | \"session.synthetic\" | \"session.skill.activated\" | \"session.shell.started\" | \"session.shell.ended\" | \"session.step.started\" | \"session.step.first-token\" | \"session.step.streamed\" | \"session.step.ended\" | \"session.step.failed\" | \"session.text.started\" | \"session.text.delta... (4061 more chars)");
           ("kind", Json.String "Query");
         ])
  in
  {
    response with
    headers =
      response.headers
      @ [ ("vary", "Origin, Accept-Encoding") ]
      @ Http_server.cors_headers request;
  }

(* --- stream serving --- *)

let connected_frame sub =
  frame
    (make_event ~type_:"server.connected"
       ~data:(Json.Object [ ("stream", Json.String sub.id) ])
       ())

let response_head_for request =
  "HTTP/1.1 200 OK\r\n"
  ^ String.concat ""
      (List.map
         (fun (name, value) -> name ^ ": " ^ value ^ "\r\n")
         (Http_server.sse_headers
         @ [ ("vary", "Origin") ]
         @ Http_server.cors_headers request))
  ^ "date: " ^ Http_server.http_date_now () ^ "\r\n"
  ^ "connection: keep-alive\r\n"
  ^ "transfer-encoding: chunked\r\n\r\n"

(* Node streams chunked: each SSE frame is one chunk. *)
let chunk_frame text =
  Printf.sprintf "%x\r\n%s\r\n" (String.length text) text

let response_head =
  response_head_for
    {
      Http_server.method_ = "GET";
      path = "/api/event";
      query = [];
      headers = [];
      body = "";
    }

type connection = {
  fd : Unix.file_descr;
  sub : subscription;
  mutable out : string;
  mutable out_offset : int;
  mutable next_heartbeat : float;
  mutable done_ : bool;
}

let queue_out conn text =
  if conn.out_offset > 0 then begin
    conn.out <-
      String.sub conn.out conn.out_offset
        (String.length conn.out - conn.out_offset)
      ^ text;
    conn.out_offset <- 0
  end
  else conn.out <- conn.out ^ text

let flush conn =
  let remaining = String.length conn.out - conn.out_offset in
  if remaining > 0 then
    match
      Unix.write conn.fd (Bytes.of_string conn.out) conn.out_offset remaining
    with
    | n -> conn.out_offset <- conn.out_offset + n
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
    | exception _ -> conn.done_ <- true

let out_drained conn = conn.out_offset >= String.length conn.out

(* Move queued frames into the socket buffer. A failed subscription
   ends the stream once what was already queued has been written. *)
let pump conn =
  let rec go () =
    match poll conn.sub with
    | Some (Ok text) ->
        queue_out conn (chunk_frame text);
        go ()
    | Some (Error _) -> conn.done_ <- true
    | None -> ()
  in
  go ()

let client_gone conn =
  let chunk = Bytes.create 1 in
  match Unix.recv conn.fd chunk 0 1 [ Unix.MSG_PEEK ] with
  | 0 -> true
  | _ -> false
  | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> false
  | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> false
  | exception _ -> true

(* Serve one event.subscribe request on an accepted socket until the
   client disconnects, the subscription fails (overflow/encoding),
   or [should_stop] says so. *)
let serve_connection ?(heartbeat = heartbeat_interval) ?should_stop bus fd
    request =
  let types = types_of_request request in
  match types with
  | Some types when invalid_types types <> [] ->
      let response = invalid_types_response request in
      Http_server.write_all fd (Http_server.render_response response)
  | _ ->
      let sub = subscribe bus ?types () in
      Unix.set_nonblock fd;
      let conn =
        {
          fd;
          sub;
          out = "";
          out_offset = 0;
          next_heartbeat = Unix.gettimeofday () +. heartbeat;
          done_ = false;
        }
      in
      queue_out conn (response_head_for request);
      queue_out conn (chunk_frame (connected_frame sub));
      queue_out conn (chunk_frame heartbeat_frame);
      let stopped () =
        match should_stop with Some f -> f () | None -> false
      in
      let rec loop () =
        pump conn;
        flush conn;
        if conn.done_ && out_drained conn then ()
        else if stopped () then ()
        else begin
          let now = Unix.gettimeofday () in
          if now >= conn.next_heartbeat then begin
            queue_out conn (chunk_frame heartbeat_frame);
            conn.next_heartbeat <- now +. heartbeat;
            flush conn
          end;
          let timeout =
            max 0.0 (min 0.05 (conn.next_heartbeat -. Unix.gettimeofday ()))
          in
          let readable, _, _ = Unix.select [ fd ] [] [] timeout in
          if readable <> [] && client_gone conn then ()
          else loop ()
        end
      in
      (try loop () with _ -> ());
      close bus sub;
      Unix.clear_nonblock fd

(* --- handlers mounting --- *)

(* Dispatch one parsed request: event.subscribe streams, everything
   else goes through Server_handlers with Http_server.handle's auth,
   routing and error semantics. Returns [true] when the request was
   the event stream (already served on [fd]). *)
let dispatch ?password ?heartbeat ?should_stop ~bus ~ctx fd request =
  match
    Protocol.match_route ~method_:request.Http_server.method_
      ~path:request.path
  with
  | Some (route, _)
    when route.operation = "event.subscribe"
         && Http_server.authorized ?password request ->
      serve_connection ?heartbeat ?should_stop bus fd request;
      true
  | _ ->
      let response =
        Http_server.handle ?password
          ~handler:(Server_handlers.handler ctx)
          request
      in
      Http_server.write_all fd (Http_server.render_response response);
      false

(* Accept loop mounting the core handlers plus the event stream.
   Single-threaded select loop: ordinary requests are answered
   inline, event.subscribe connections stay registered and are
   pumped (frames, heartbeat, disconnect) between accepts, so a
   long-lived stream never blocks the handlers. The bus is not
   thread-safe: publish from the serving thread (or synchronize
   externally), like the rest of this codebase's stores. *)

let serve_fd ?password ?(heartbeat = heartbeat_interval) ?should_stop ~bus
    ~ctx fd =
  let stopped () = match should_stop with Some f -> f () | None -> false in
  let connections = ref [] in
  let drop conn =
    close bus conn.sub;
    (try Unix.close conn.fd with _ -> ());
    connections := List.filter (fun other -> other != conn) !connections
  in
  while not (stopped ()) do
    let fds = fd :: List.map (fun conn -> conn.fd) !connections in
    let readable, _, _ = Unix.select fds [] [] 0.02 in
    if List.mem fd readable then begin
      let client, _ = Unix.accept ~cloexec:true fd in
      try
        let raw = Http_server.read_request client in
        match Http_server.parse_request raw with
        | Ok request -> (
            let is_event =
              match
                Protocol.match_route ~method_:request.method_
                  ~path:request.path
              with
              | Some (route, _) -> route.operation = "event.subscribe"
              | None -> false
            in
            if is_event && Http_server.authorized ?password request then
              match types_of_request request with
              | Some types when invalid_types types <> [] ->
                  Http_server.write_all client
                    (Http_server.render_response
                       (invalid_types_response request));
                  Unix.close client
              | types ->
                  let sub = subscribe bus ?types () in
                  Unix.set_nonblock client;
                  let conn =
                    {
                      fd = client;
                      sub;
                      out = "";
                      out_offset = 0;
                      next_heartbeat = Unix.gettimeofday () +. heartbeat;
                      done_ = false;
                    }
                  in
                  queue_out conn (response_head_for request);
                  queue_out conn (chunk_frame (connected_frame sub));
                  queue_out conn (chunk_frame heartbeat_frame);
                  connections := conn :: !connections
            else begin
              ignore
                (dispatch ?password ~heartbeat ?should_stop ~bus ~ctx client
                   request);
              Unix.close client
            end)
        | Error message ->
            Http_server.write_all client
              (Http_server.render_response
                 (Http_server.error_response "InvalidRequestError" message));
            Unix.close client
      with _ -> (try Unix.close client with _ -> ())
    end;
    let now = Unix.gettimeofday () in
    List.iter
      (fun conn ->
        if now >= conn.next_heartbeat && not conn.done_ then begin
          queue_out conn (chunk_frame heartbeat_frame);
          conn.next_heartbeat <- now +. heartbeat
        end;
        pump conn;
        flush conn;
        if
          (conn.done_ && out_drained conn)
          || (List.mem conn.fd readable && client_gone conn)
        then drop conn)
      !connections
  done;
  List.iter drop !connections

let serve ?password ?heartbeat ?should_stop ~bus ~ctx ?host ~port () =
  let fd = Http_server.listen ?host ~port () in
  serve_fd ?password ?heartbeat ?should_stop ~bus ~ctx fd
