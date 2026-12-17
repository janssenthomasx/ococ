(* Open Responses WebSocket channel (protocols/open-responses-channel.ts
   + open-responses-continuation.ts + route/transport/websocket-pool.ts):
   response.create frames over a per-session socket, continuation
   checkpoints with previous_response_id deltas, rejected-continuation
   retry-full, sticky HTTP fallback on connect failure. The socket
   itself is carried by a system bun host subprocess (never embedded,
   same rule as the fetch transport); without bun the caller falls
   back to HTTP, as the pool does when no connector is available. *)

let protocol = "open-responses.websocket.v1"

let to_websocket_url url =
  let swap prefix replacement =
    if
      String.length url >= String.length prefix
      && String.sub url 0 (String.length prefix) = prefix
    then
      Some
        (replacement
        ^ String.sub url (String.length prefix)
            (String.length url - String.length prefix))
    else None
  in
  match swap "https://" "wss://" with
  | Some _ as value -> value
  | None -> swap "http://" "ws://"

(* channel message(): strip stream/stream_options/background, tag
   response.create. Body must be a JSON object. *)
let channel_message body =
  match Json.parse body with
  | Ok (Json.Object fields) ->
      let fields =
        List.filter
          (fun (name, _) ->
            not (List.mem name [ "stream"; "stream_options"; "background" ]))
          fields
      in
      Ok (Json.Object (("type", Json.String "response.create") :: fields))
  | _ -> Error "Open Responses WebSocket body must be a JSON object"

let field name = function
  | Json.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Json.String value) -> Some value | _ -> None

(* ---- continuation checkpoint ---- *)

type checkpoint = {
  response_id : string;
  request : Json.t; (* channel message *)
  output : Json.t list;
}

let rec canonical = function
  | Json.Object fields ->
      let fields =
        List.sort (fun (a, _) (b, _) -> String.compare a b) fields
      in
      "{"
      ^ String.concat ","
          (List.map
             (fun (name, value) ->
               Json.to_string (Json.String name) ^ ":" ^ canonical value)
             fields)
      ^ "}"
  | Json.Array items ->
      "[" ^ String.concat "," (List.map canonical items) ^ "]"
  | other -> Json.to_string other

let comparable item =
  match (string_field "type" item, string_field "role" item) with
  | Some "message", Some "assistant" ->
      let content =
        match field "content" item with
        | Some (Json.Array parts) ->
            Json.Array
              (List.map
                 (fun part ->
                   if string_field "type" part = Some "output_text" then
                     Json.Object
                       [
                         ("type", Json.String "output_text");
                         ( "text",
                           Option.value (field "text" part) ~default:Json.Null );
                       ]
                   else part)
                 parts)
        | _ -> Option.value (field "content" item) ~default:Json.Null
      in
      Json.Object
        ([ ("role", Json.String "assistant"); ("content", content) ]
        @ (match field "phase" item with
           | Some phase -> [ ("phase", phase) ]
           | None -> []))
  | Some "function_call", _ ->
      let arguments =
        match field "arguments" item with
        | Some (Json.String text) -> (
            match Json.parse text with Ok json -> json | Error _ -> Json.String text)
        | Some other -> other
        | None -> Json.Null
      in
      Json.Object
        [
          ("type", Json.String "function_call");
          ("call_id", Option.value (field "call_id" item) ~default:Json.Null);
          ("name", Option.value (field "name" item) ~default:Json.Null);
          ("arguments", arguments);
        ]
  | Some "custom_tool_call", _ ->
      Json.Object
        [
          ("type", Json.String "custom_tool_call");
          ("call_id", Option.value (field "call_id" item) ~default:Json.Null);
          ("name", Option.value (field "name" item) ~default:Json.Null);
          ("input", Option.value (field "input" item) ~default:Json.Null);
        ]
  | Some "reasoning", _ ->
      Json.Object
        [
          ("type", Json.String "reasoning");
          ("summary", Option.value (field "summary" item) ~default:Json.Null);
          ( "encrypted_content",
            Option.value (field "encrypted_content" item) ~default:Json.Null );
        ]
  | _ -> item

let invariant request =
  match request with
  | Json.Object fields ->
      let has_budget = List.mem_assoc "max_output_tokens" fields in
      let fields =
        List.filter
          (fun (name, _) ->
            not
              (List.mem name
                 [ "type"; "input"; "previous_response_id"; "max_output_tokens" ]))
          fields
      in
      Json.Object
        (fields
        @ if has_budget then [ ("max_output_tokens", Json.Bool true) ] else [])
  | other -> other

let input_items request =
  match field "input" request with
  | Some (Json.Array items) -> Some items
  | _ -> None

let incremental request (checkpoint : checkpoint) =
  match (input_items request, input_items checkpoint.request) with
  | Some input, Some previous_input
    when canonical (invariant request)
         = canonical (invariant checkpoint.request) ->
      let baseline = previous_input @ checkpoint.output in
      if List.length input <= List.length baseline then None
      else
        let rec prefix_matches index = function
          | [] -> true
          | item :: rest ->
              canonical (comparable item)
              = canonical (comparable (List.nth input index))
              && prefix_matches (index + 1) rest
        in
        if prefix_matches 0 baseline then
          Some
            (List.filteri (fun index _ -> index >= List.length baseline) input)
        else None
  | _ -> None

type mode = Full | Incremental

let create ?checkpoint request =
  (* previous_response_id never rides a full send *)
  let request =
    match request with
    | Json.Object fields ->
        Json.Object
          (List.filter (fun (name, _) -> name <> "previous_response_id") fields)
    | other -> other
  in
  match checkpoint with
  | Some checkpoint -> (
      match incremental request checkpoint with
      | Some delta -> (
          match request with
          | Json.Object fields ->
              let fields =
                List.filter (fun (name, _) -> name <> "input") fields
              in
              ( Json.Object
                  (fields
                  @ [
                      ("input", Json.Array delta);
                      ("previous_response_id", Json.String checkpoint.response_id);
                    ]),
                Incremental )
          | _ -> (request, Full))
      | None -> (request, Full))
  | None -> (request, Full)

(* ---- observer ---- *)

type observation =
  | Frame
  | Completed of checkpoint option
  | Incomplete
  | Provider_failure of Provider_transport.error
  | Rejected of string * Provider_transport.error (* recovery *)

type observer = {
  name : string;
  mutable response_id : string option;
  mutable terminal : bool;
  mutable output : Json.t list;
  request : Json.t;
  mode : mode;
}

let make_observer ~name ~request ~mode =
  { name; response_id = None; terminal = false; output = []; request; mode }

let event_error _observer message frame =
  Provider_transport.make_error ~message ~problem:"invalid-output"
    ~body:frame ()

let provider_failure observer frame event =
  let detail =
    match field "error" event with
    | Some error -> error
    | None -> (
        match field "response" event with
        | Some response -> Option.value (field "error" response) ~default:Json.Null
        | None -> Json.Null)
  in
  let message =
    Option.value (string_field "message" detail)
      ~default:(observer.name ^ " stream error")
  in
  let code = string_field "code" detail in
  ( code,
    Provider_transport.make_error ~message ~problem:"internal" ?code
      ~body:frame () )

let observe observer frame =
  match Json.parse frame with
  | Error _ ->
      Provider_failure
        (event_error observer
           (Printf.sprintf "Invalid %s WebSocket event" observer.name)
           frame)
  | Ok event -> (
      let type_ = Option.value (string_field "type" event) ~default:"" in
      if observer.terminal then
        Provider_failure
          (event_error observer
             (Printf.sprintf "%s emitted %s after a terminal event"
                observer.name type_)
             frame)
      else if type_ = "error" || type_ = "response.failed" then begin
        observer.terminal <- true;
        let response_id =
          match field "response" event with
          | Some response -> string_field "id" response
          | None -> None
        in
        match (observer.response_id, response_id) with
        | Some expected, Some actual when expected <> actual ->
            Provider_failure
              (event_error observer
                 (observer.name ^ " response ID changed during execution")
                 frame)
        | _ ->
            let code, error = provider_failure observer frame event in
            (match code with
             | Some "previous_response_not_found" ->
                 Rejected ("retry-full", error)
             | Some "websocket_connection_limit_reached" ->
                 Rejected ("rotate-and-retry-full", error)
             | _ ->
                 if observer.mode = Incremental then
                   Rejected ("retry-full", error)
                 else Provider_failure error)
      end
      else if type_ = "response.created" then
        let created =
          match field "response" event with
          | Some response -> string_field "id" response
          | None -> None
        in
        if observer.response_id <> None then
          Provider_failure
            (event_error observer
               (observer.name ^ " emitted duplicate response.created")
               frame)
        else
          match created with
          | None | Some "" ->
              Provider_failure
                (event_error observer
                   (observer.name
                  ^ " response.created is missing response.id")
                   frame)
          | Some id ->
              observer.response_id <- Some id;
              Frame
      else if
        not
          (String.length type_ >= 9 && String.sub type_ 0 9 = "response.")
      then Frame
      else if observer.response_id = None then
        Provider_failure
          (event_error observer
             (Printf.sprintf "%s emitted %s before response.created"
                observer.name type_)
             frame)
      else
        let response_id =
          match field "response" event with
          | Some response -> string_field "id" response
          | None -> None
        in
        match (observer.response_id, response_id) with
        | Some expected, Some actual when expected <> actual ->
            Provider_failure
              (event_error observer
                 (observer.name ^ " response ID changed during execution")
                 frame)
        | _ ->
            if type_ = "response.output_item.done" then
              (match field "item" event with
               | Some item -> observer.output <- observer.output @ [ item ]
               | None -> ());
            if type_ = "response.completed" then begin
              observer.terminal <- true;
              let trigger =
                match input_items observer.request with
                | Some items ->
                    List.exists
                      (fun item ->
                        string_field "type" item = Some "compaction_trigger")
                      items
                | None -> false
              in
              if trigger then Completed None
              else
                match response_id with
                | Some id when String.trim id <> "" ->
                    let output =
                      match field "response" event with
                      | Some response -> (
                          match field "output" response with
                          | Some (Json.Array (_ :: _ as items)) -> items
                          | _ -> observer.output)
                      | None -> observer.output
                    in
                    Completed
                      (Some
                         {
                           response_id = id;
                           request = observer.request;
                           output;
                         })
                | _ -> Completed None
            end
            else if type_ = "response.incomplete" then begin
              observer.terminal <- true;
              Incomplete
            end
            else Frame)

(* ---- bun host pool ---- *)

type host = {
  pid : int;
  to_host : Unix.file_descr;
  from_host : Unix.file_descr;
  mutable buffer : string;
  mutable pending : string list;
  mutable checkpoint : checkpoint option;
  affinity : string;
  opened_at : float;
}

type entry = Host of host | Sticky_fallback

let pool : (string, entry) Hashtbl.t = Hashtbl.create 8
let pool_mutex = Mutex.create ()
let stream_failures : (string, int) Hashtbl.t = Hashtbl.create 8

(* websocket-pool.ts Event/onEvent + counters: connect,
   connect-failure, reuse, rotation, reconnect, send, terminal,
   rejection, cancellation, ambiguous-delivery, protocol-failure,
   fallback, close. *)
type event = {
  type_ : string;
  session : string;
  attributes : (string * string) list;
}

let on_event : (event -> unit) ref = ref (fun _ -> ())
let counters : (string, int) Hashtbl.t = Hashtbl.create 16

let emit session type_ attributes =
  Mutex.lock pool_mutex;
  Hashtbl.replace counters type_
    (Option.value (Hashtbl.find_opt counters type_) ~default:0 + 1);
  Mutex.unlock pool_mutex;
  (try !on_event { type_; session; attributes } with _ -> ())

let metrics () =
  Mutex.lock pool_mutex;
  let items = Hashtbl.fold (fun k v acc -> (k, v) :: acc) counters [] in
  Mutex.unlock pool_mutex;
  List.sort (fun (a, _) (b, _) -> String.compare a b) items

let reset_metrics () =
  Mutex.lock pool_mutex;
  Hashtbl.clear counters;
  Mutex.unlock pool_mutex

let default_rotate_after_ms = 55 * 60 * 1000
let default_connect_timeout_ms = 15 * 1000
let max_stream_failures = 5
let session_locks : (string, Mutex.t) Hashtbl.t = Hashtbl.create 8

let session_lock session =
  Mutex.lock pool_mutex;
  let lock =
    match Hashtbl.find_opt session_locks session with
    | Some lock -> lock
    | None ->
        let lock = Mutex.create () in
        Hashtbl.replace session_locks session lock;
        lock
  in
  Mutex.unlock pool_mutex;
  lock

let host_script =
  "let ws=null,queue=[],ready=false;"
  ^ "const out=o=>process.stdout.write(JSON.stringify(o)+'\\n');"
  ^ "const send=m=>{if(ready)ws.send(m);else queue.push(m)};"
  ^ "let buf='';process.stdin.on('data',d=>{buf+=d;let i;"
  ^ "while((i=buf.indexOf('\\n'))>=0){const line=buf.slice(0,i);buf=buf.slice(i+1);"
  ^ "if(!line)continue;let msg;try{msg=JSON.parse(line)}catch{continue}"
  ^ "if(msg.init){try{ws=new WebSocket(msg.url,{headers:msg.headers});}catch(e){out({error:String(e&&e.message||e)});continue}"
  ^ "ws.onopen=()=>{ready=true;out({ready:true});for(const m of queue)ws.send(m);queue=[]};"
  ^ "ws.onmessage=e=>out({frame:String(e.data)});"
  ^ "ws.onerror=e=>out({error:String(e&&e.message||'WebSocket error')});"
  ^ "ws.onclose=e=>out({closed:e.code||1006});}"
  ^ "else if(msg.message!==undefined)send(msg.message);"
  ^ "else if(msg.close){try{ws&&ws.close()}catch{} process.exit(0)}}});"

let write_line fd text =
  let bytes = Bytes.of_string (text ^ "\n") in
  let rec go offset =
    if offset < Bytes.length bytes then
      go (offset + Unix.write fd bytes offset (Bytes.length bytes - offset))
  in
  go 0

let read_line host ~timeout_ms =
  match host.pending with
  | line :: rest ->
      host.pending <- rest;
      Some line
  | [] ->
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  let rec go () =
    match String.index_opt host.buffer '\n' with
    | Some index ->
        let line = String.sub host.buffer 0 index in
        host.buffer <-
          String.sub host.buffer (index + 1)
            (String.length host.buffer - index - 1);
        Some line
    | None ->
        let remaining = deadline -. Unix.gettimeofday () in
        if remaining <= 0. then None
        else
          match Unix.select [ host.from_host ] [] [] remaining with
          | [ _ ], _, _ ->
              let chunk = Bytes.create 65536 in
              (match Unix.read host.from_host chunk 0 (Bytes.length chunk) with
               | 0 -> None
               | n ->
                   host.buffer <-
                     host.buffer ^ Bytes.sub_string chunk 0 n;
                   go ()
               | exception Unix.Unix_error _ -> None)
          | _ -> None
          | exception Unix.Unix_error _ -> None
  in
  go ()

let close_host host =
  (try write_line host.to_host "{\"close\":true}" with _ -> ());
  (try Unix.close host.to_host with _ -> ());
  (try Unix.close host.from_host with _ -> ());
  (try ignore (Unix.waitpid [ Unix.WNOHANG ] host.pid) with _ -> ())

let spawn_host ~url ~headers ~affinity =
  match Provider_transport.find_bun () with
  | None -> None
  | Some bun ->
      let to_r, to_w = Unix.pipe ~cloexec:true () in
      let from_r, from_w = Unix.pipe ~cloexec:true () in
      Unix.set_close_on_exec to_w;
      Unix.set_close_on_exec from_r;
      let pid =
        Unix.create_process bun [| bun; "-e"; host_script |] to_r from_w
          Unix.stderr
      in
      Unix.close to_r;
      Unix.close from_w;
      let host =
        {
          pid;
          to_host = to_w;
          from_host = from_r;
          buffer = "";
          pending = [];
          checkpoint = None;
          affinity;
          opened_at = Unix.gettimeofday ();
        }
      in
      let init =
        Json.Object
          [
            ("init", Json.Bool true);
            ("url", Json.String url);
            ( "headers",
              Json.Object
                (List.map (fun (k, v) -> (k, Json.String v)) headers) );
          ]
      in
      (try write_line host.to_host (Json.to_string init)
       with _ -> ());
      Some host

type outcome =
  | Done
  | Fallback (* sticky HTTP *)
  | Failed of Provider_transport.error

let max_frame_bytes = 16 * 1024 * 1024

(* Connector connect resolves on open (15s default): wait for the
   host ready line before sending; error/close/timeout is a connect
   failure. Non-ready lines queue for the exchange reader. *)
let wait_ready host ~timeout_ms =
  let rec go () =
    match read_line host ~timeout_ms with
    | None -> false
    | Some line -> (
        match Json.parse line with
        | Ok json when field "ready" json <> None -> true
        | Ok json when field "error" json <> None -> false
        | Ok json when field "closed" json <> None -> false
        | _ ->
            host.pending <- host.pending @ [ line ];
            go ())
  in
  go ()

let set_entry session entry =
  Mutex.lock pool_mutex;
  (match entry with
   | Some entry -> Hashtbl.replace pool session entry
   | None -> Hashtbl.remove pool session);
  Mutex.unlock pool_mutex

(* Consecutive socket losses: after 5 a sticky session stays on
   HTTP (websocket-pool.ts streamFailure). Terminal resets. *)
let note_stream_failure session =
  Mutex.lock pool_mutex;
  let count =
    Option.value (Hashtbl.find_opt stream_failures session) ~default:0 + 1
  in
  Hashtbl.replace stream_failures session count;
  Mutex.unlock pool_mutex;
  if count >= max_stream_failures then begin
    set_entry session (Some Sticky_fallback);
    emit session "fallback" [ ("reason", "stream-failures") ]
  end

let reset_stream_failures session =
  Mutex.lock pool_mutex;
  Hashtbl.remove stream_failures session;
  Mutex.unlock pool_mutex

(* Pool.close/closeAll: forget the session, HTTP fallback included. *)
let close session =
  Mutex.lock pool_mutex;
  let entry = Hashtbl.find_opt pool session in
  Hashtbl.remove pool session;
  Hashtbl.remove stream_failures session;
  Mutex.unlock pool_mutex;
  match entry with
  | Some (Host host) ->
      close_host host;
      emit session "close" []
  | _ -> ()

let close_all () =
  Mutex.lock pool_mutex;
  let sessions = Hashtbl.fold (fun k _ acc -> k :: acc) pool [] in
  Mutex.unlock pool_mutex;
  List.iter close sessions

(* One exchange on the session socket. [on_payload] receives each
   frame (the Responses parser step); rejected continuations retry
   full once, rotating the socket on connection-limit. Sockets
   rotate on affinity change or age (rotateAfterMs: openai/azure
   55m, xai 24m). on_handshake/on_send/on_receive are the pool
   interceptor hooks. *)
let execute_locked ~session ~name ~idle_timeout_ms
    ?(rotate_after_ms = default_rotate_after_ms)
    ?(connect_timeout_ms = default_connect_timeout_ms) ?on_handshake
    ?on_send ?on_receive (request : Provider_transport.request) ~on_payload =
  match channel_message request.body with
  | Error message ->
      Failed
        (Provider_transport.make_error ~message ~problem:"invalid-request" ())
  | Ok channel -> (
      match to_websocket_url request.url with
      | None -> Fallback
      | Some url -> (
          match Provider_transport.auth_headers request with
          | Error error -> Failed error
          | Ok headers ->
              let headers =
                List.filter
                  (fun (name, _) ->
                    String.lowercase_ascii name <> "content-length")
                  headers
              in
              let url, headers =
                match on_handshake with
                | Some hook -> hook (url, headers)
                | None -> (url, headers)
              in
              let affinity =
                url ^ "\n"
                ^ String.concat "\n"
                    (List.map (fun (k, v) -> k ^ ": " ^ v) headers)
              in
              Mutex.lock pool_mutex;
              let entry = Hashtbl.find_opt pool session in
              Mutex.unlock pool_mutex;
              match entry with
              | Some Sticky_fallback -> Fallback
              | _ ->
                  let spawn () =
                    match spawn_host ~url ~headers ~affinity with
                    | None -> None
                    | Some host ->
                        if wait_ready host ~timeout_ms:connect_timeout_ms
                        then begin
                          emit session "connect" [];
                          Some host
                        end
                        else begin
                          close_host host;
                          emit session "connect-failure" [];
                          emit session "fallback" [];
                          set_entry session (Some Sticky_fallback);
                          None
                        end
                  in
                  let host =
                    match entry with
                    | Some (Host host) ->
                        let rotation =
                          if host.affinity <> affinity then Some "affinity"
                          else if
                            (Unix.gettimeofday () -. host.opened_at) *. 1000.
                            >= float_of_int rotate_after_ms
                          then Some "age"
                          else None
                        in
                        (match rotation with
                         | Some reason ->
                             emit session "rotation" [ ("reason", reason) ];
                             emit session "reconnect" [];
                             close_host host;
                             emit session "close" [];
                             spawn ()
                         | None ->
                             emit session "reuse" [];
                             Some host)
                    | _ -> spawn ()
                  in
                  (match host with
                   | None -> Fallback
                   | Some host ->
                       let rec attempt host retried =
                         let message, mode =
                           create ?checkpoint:host.checkpoint channel
                         in
                         let observer =
                           make_observer ~name ~request:channel ~mode
                         in
                         let frame = Json.to_string message in
                         let frame =
                           match on_send with
                           | Some hook -> hook frame
                           | None -> frame
                         in
                         let sent =
                           try
                             write_line host.to_host
                               (Json.to_string
                                  (Json.Object
                                     [ ("message", Json.String frame) ]));
                             true
                           with _ -> false
                         in
                         if not sent then begin
                           close_host host;
                           emit session "fallback" [];
                           set_entry session (Some Sticky_fallback);
                           Fallback
                         end
                         else begin
                           emit session "send" [];
                           let rec read_loop () =
                             match read_line host ~timeout_ms:idle_timeout_ms with
                             | None ->
                                 close_host host;
                                 set_entry session None;
                                 emit session "protocol-failure" [];
                                 note_stream_failure session;
                                 Failed
                                   (Provider_transport.make_error
                                      ~message:"WebSocket idle timeout"
                                      ~problem:"network" ~retryable:true ())
                             | Some line -> (
                                 match Json.parse line with
                                 | Ok json when field "ready" json <> None ->
                                     read_loop ()
                                 | Ok json when field "frame" json <> None ->
                                     let frame =
                                       Option.value
                                         (string_field "frame" json)
                                         ~default:""
                                     in
                                     let frame =
                                       match on_receive with
                                       | Some hook -> hook frame
                                       | None -> frame
                                     in
                                     if String.length frame > max_frame_bytes
                                     then begin
                                       close_host host;
                                       emit session "fallback"
                                         [ ("reason", "message-too-large") ];
                                       set_entry session
                                         (Some Sticky_fallback);
                                       Fallback
                                     end
                                     else
                                       let observation =
                                         observe observer frame
                                       in
                                       (match observation with
                                        | Provider_failure _ | Rejected _ ->
                                            ()
                                        | _ -> on_payload frame);
                                       (match observation with
                                        | Frame -> read_loop ()
                                        | Completed checkpoint ->
                                            host.checkpoint <- checkpoint;
                                            set_entry session (Some (Host host));
                                            reset_stream_failures session;
                                            emit session "terminal"
                                              [ ("type", "completed") ];
                                            Done
                                        | Incomplete ->
                                            host.checkpoint <- None;
                                            set_entry session (Some (Host host));
                                            reset_stream_failures session;
                                            emit session "terminal"
                                              [ ("type", "incomplete") ];
                                            Done
                                        | Provider_failure error ->
                                            reset_stream_failures session;
                                            emit session "terminal"
                                              [ ("type", "provider-failure") ];
                                            close_host host;
                                            set_entry session None;
                                            emit session "close" [];
                                            Failed error
                                        | Rejected (recovery, error) ->
                                            reset_stream_failures session;
                                            emit session "terminal"
                                              [ ("type", "rejected") ];
                                            emit session "rejection"
                                              [ ("recovery", recovery) ];
                                            if retried then Failed error
                                            else if
                                              recovery
                                              = "rotate-and-retry-full"
                                            then begin
                                              emit session "rotation"
                                                [ ("reason", "rejected") ];
                                              emit session "reconnect" [];
                                              close_host host;
                                              emit session "close" [];
                                              match spawn () with
                                              | Some fresh ->
                                                  attempt fresh true
                                              | None -> Fallback
                                            end
                                            else begin
                                              host.checkpoint <- None;
                                              attempt host true
                                            end)
                                 | Ok json when field "closed" json <> None ->
                                     close_host host;
                                     if observer.response_id = None then begin
                                       emit session "connect-failure" [];
                                       emit session "fallback" [];
                                       set_entry session
                                         (Some Sticky_fallback);
                                       Fallback
                                     end
                                     else begin
                                       set_entry session None;
                                       emit session "protocol-failure" [];
                                       note_stream_failure session;
                                       Failed
                                         (Provider_transport.make_error
                                            ~message:
                                              "WebSocket closed before a \
                                               terminal event"
                                            ~problem:"network" ~retryable:true
                                            ())
                                     end
                                 | Ok json when field "error" json <> None ->
                                     let message =
                                       Option.value
                                         (string_field "error" json)
                                         ~default:"WebSocket error"
                                     in
                                     close_host host;
                                     if observer.response_id = None then begin
                                       emit session "connect-failure" [];
                                       emit session "fallback" [];
                                       set_entry session
                                         (Some Sticky_fallback);
                                       Fallback
                                     end
                                     else begin
                                       set_entry session None;
                                       emit session "protocol-failure" [];
                                       note_stream_failure session;
                                       Failed
                                         (Provider_transport.make_error
                                            ~message ~problem:"network"
                                            ~retryable:true ())
                                     end
                                 | _ -> read_loop ())
                           in
                           read_loop ()
                         end
                       in
                       attempt host false)))

(* Concurrent calls on one session serialize; frames never
   interleave (websocket-pool.ts owner queue). *)
let execute ~session ~name ~idle_timeout_ms ?rotate_after_ms
    ?connect_timeout_ms ?on_handshake ?on_send ?on_receive request
    ~on_payload =
  let lock = session_lock session in
  Mutex.lock lock;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock lock)
    (fun () ->
      execute_locked ~session ~name ~idle_timeout_ms ?rotate_after_ms
        ?connect_timeout_ms ?on_handshake ?on_send ?on_receive request
        ~on_payload)
