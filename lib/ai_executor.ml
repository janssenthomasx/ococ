(* Port of opencode packages/ai executor + websocket pool pure logic
   (route/executor.ts, route/transport/websocket*.ts; read as text
   only). Effect/Stream become synchronous scripted handlers with a
   virtual clock; classification delegates to Provider_error. *)

module PE = Provider_error

type cause = { message : string; code : string option; inner : cause option }

let cause ?code ?inner message = { message; code; inner }

type error = {
  reason : PE.reason;
  cause : cause option;
  rate_limit : (string * (string * string) list) list option;
  phase : string option;
}

let make_error ?cause ?rate_limit ?phase reason = { reason; cause; rate_limit; phase }
let message_of_error e = e.reason.PE.message
let is_retryable e = PE.is_retryable e.reason

let trim = String.trim

let parse_retry_after headers =
  let get name =
    List.find_map
      (fun (k, v) -> if String.lowercase_ascii k = name then Some v else None)
      headers
  in
  let number value scale =
    match value with
    | None -> None
    | Some raw ->
        let raw = trim raw in
        if raw = "" then None
        else
          match float_of_string_opt raw with
          | None -> None
          | Some n ->
              let ms = n *. scale in
              if ms >= 9007199254740991. then Some 9007199254740991
              else Some (int_of_float ms)
  in
  match number (get "retry-after-ms") 1. with
  | Some _ as v -> v
  | None -> number (get "retry-after") 1000.

let lower_headers headers =
  List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers

(* Rate-limit diagnostics: OpenAI x-ratelimit-* and Anthropic
   anthropic-ratelimit-* layouts, grouped limit/remaining/reset. *)
let rate_limit_diagnostics headers =
  let headers = lower_headers headers in
  let collect prefix suffix =
    List.filter_map
      (fun (k, v) ->
        let lp = String.length prefix and ls = String.length suffix in
        if
          String.length k > lp + ls
          && String.sub k 0 lp = prefix
          && String.sub k (String.length k - ls) ls = suffix
        then Some (String.sub k lp (String.length k - lp - ls), v)
        else None)
      headers
  in
  let groups =
    [
      ("limit", collect "x-ratelimit-limit-" "" @ collect "anthropic-ratelimit-" "-limit");
      ( "remaining",
        collect "x-ratelimit-remaining-" "" @ collect "anthropic-ratelimit-" "-remaining" );
      ("reset", collect "x-ratelimit-reset-" "" @ collect "anthropic-ratelimit-" "-reset");
    ]
  in
  if List.for_all (fun (_, v) -> v = []) groups then None else Some groups

(* RequestExecutor.httpFailure: externally captured HTTP errors keep
   their body/cause; http context exists only with url+status. *)
let http_failure ~message ?url ?status ?(headers = []) ?body ?cause () =
  let headers = lower_headers headers in
  let http =
    match (url, status) with
    | Some url, Some status -> Some { PE.url; status; headers }
    | _ -> None
  in
  let reason =
    PE.classify_provider_failure ~message ?status ?raw_body:body ?http
      ?retry_after_ms:(parse_retry_after headers) ()
  in
  make_error ?cause ~rate_limit:(Option.value (rate_limit_diagnostics headers) ~default:[])
    { reason with PE.body = (match body with Some _ -> body | None -> reason.PE.body) }
  |> fun e -> { e with rate_limit = rate_limit_diagnostics headers }

let strip_query_fragment url =
  let cut =
    List.fold_left
      (fun acc c ->
        match String.index_opt url c with
        | Some i -> min acc i
        | None -> acc)
      (String.length url) [ '?'; '#' ]
  in
  String.sub url 0 cut

let is_html body =
  let lower = String.lowercase_ascii (trim body) in
  let starts prefix =
    String.length lower >= String.length prefix
    && String.sub lower 0 (String.length prefix) = prefix
  in
  starts "<!doctype html" || starts "<html"

(* Executor error message for a status response. *)
let status_error_message ~method_ ~url ~status ~body =
  match PE.provider_error_message body with
  | Some message -> message
  | None ->
      if trim body = "" || is_html body then
        Printf.sprintf "Provider request failed with HTTP %d (%s %s)" status method_
          (strip_query_fragment url)
      else
        let shown =
          if Tui_util.utf8_length body > 2000 then Tui_util.utf8_prefix body 2000 ^ "…" else body
        in
        Printf.sprintf "Provider request failed with HTTP %d: %s" status shown

type request = {
  method_ : string;
  url : string;
  headers : (string * string) list;
  tls : (string * string) option;
}

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
  (* body read failure after headers, with native cause chain *)
  read_failure : cause option;
  chunks : string list;
}

let respond ?(status = 200) ?(headers = []) ?read_failure ?(chunks = []) body =
  { status; headers; body; read_failure; chunks }

type handler = request -> (response, error) result
type middleware = request -> handler -> (response, error) result

let current_tls : (string * string) option ref = ref None
let in_scoped = ref false

let rec deepest_cause c = match c.inner with Some inner -> deepest_cause inner | None -> c

(* Transport failure: unwrap native cause; message is
   "CODE: detail" when a code exists, else the cause message. *)
let transport_error ~url (c : cause) =
  let deep = deepest_cause c in
  let message =
    match deep.code with
    | Some code -> code ^ ": " ^ deep.message
    | None -> deep.message
  in
  let reason =
    {
      (PE.make_reason "Network" message) with
      PE.transport = Some "http";
      operation = Some "request";
      code = deep.code;
    }
  in
  ignore url;
  make_error ~cause:c reason

let network_read_error ~url ~status (c : cause option) =
  let message, code =
    match c with
    | Some c ->
        let deep = deepest_cause c in
        ( (match deep.code with
          | Some code ->
              "Connection lost while reading the response: " ^ code ^ ": " ^ deep.message
          | None -> "Connection lost while reading the response"),
          deep.code )
    | None -> ("Connection lost while reading the response", None)
  in
  let reason =
    {
      (PE.make_reason "Network" message) with
      PE.transport = Some "http";
      operation = Some "read";
      code;
      http = Some { PE.url; status; headers = [] };
    }
  in
  make_error ?cause:c reason

type executor = {
  shared : middleware list;
  handler : handler;
}

let make_executor ?(shared = []) handler = { shared; handler }

(* Execute once (no retry). Middleware order: shared, scoped
   outer-first, per-call, handler. A request scoped middleware sends
   itself is not re-wrapped in scoped middleware. *)
let execute ?(scoped = []) ?per_call executor (req : request) =
  let base (req : request) =
    current_tls := req.tls;
    let result = executor.handler req in
    current_tls := None;
    result
  in
  let chain =
    let layers =
      executor.shared
      @ (if !in_scoped then [] else scoped)
      @ (match per_call with Some m -> [ m ] | None -> [])
    in
    List.fold_right (fun mw next req -> mw req next) layers base
  in
  let was_scoped = !in_scoped in
  if scoped <> [] then in_scoped := true;
  let result =
    try chain req
    with exn ->
      Error
        (make_error
           (PE.make_reason "Provider" (Printexc.to_string exn)))
  in
  in_scoped := was_scoped;
  match result with
  | Error _ as e -> e
  | Ok response ->
      if response.status >= 400 then
        let message =
          status_error_message ~method_:req.method_ ~url:req.url
            ~status:response.status ~body:response.body
        in
        let body = if response.read_failure <> None then None else Some response.body in
        let cause =
          match response.read_failure with
          | Some c -> Some c
          | None -> None
        in
        Error
          (http_failure ~message ~url:req.url ~status:response.status
             ~headers:response.headers ?body ?cause ())
      else Ok response

(* Read a successful response body; a mid-stream failure is a
   Network/read error, never a decode error, retryable. *)
let read_body (req : request) (response : response) =
  match response.read_failure with
  | Some c -> Error (network_read_error ~url:req.url ~status:response.status (Some c))
  | None -> Ok (response.chunks, response.body)

let middleware_error message =
  make_error ~cause:(cause message) (PE.make_reason "Provider" message)

(* ---- WebSocket channel execution ---- *)

type socket_state = Connecting | Open | Closed

type connection = {
  mutable state : socket_state;
  mutable closes : int list;
  sent : string list ref;
  send_failure : cause option;
}

let make_connection ?(state = Open) ?send_failure () =
  { state; closes = []; sent = ref []; send_failure }

let ws_error ~message ?code ?phase ?delivery ?body ?cause () =
  let reason =
    {
      (PE.make_reason "Network" message) with
      PE.transport = Some "websocket";
      code;
      delivery;
      body;
    }
  in
  make_error ?cause ?phase reason

let close_event_error ~code ~reason =
  ws_error ~message:(Printf.sprintf "WebSocket closed with code %d" code)
    ~code:(string_of_int code) ~phase:"close" ~body:reason
    ~cause:(cause reason) ()

let opening_error ~message ~cause:c =
  ws_error ~message ~phase:"connect" ~delivery:"not-sent" ~cause:c ()

let send_frame conn frame =
  if conn.state <> Open then
    Error
      (ws_error ~message:"WebSocket is not open" ~phase:"send"
         ~delivery:"not-sent" ())
  else
    match conn.send_failure with
    | Some c -> Error (ws_error ~message:c.message ~phase:"send" ~cause:c ())
    | None ->
        conn.sent := !(conn.sent) @ [ frame ];
        Ok ()

let max_frame_bytes = 16 * 1024 * 1024

type frame = Text of string | Binary of string

let receive_frame conn = function
  | Binary _ ->
      Error
        (ws_error ~message:"Binary WebSocket frames are not supported"
           ~code:"message" ~phase:"receive" ~delivery:"accepted" ())
  | Text text ->
      if String.length text > max_frame_bytes then (
        conn.closes <- conn.closes @ [ 1009 ];
        Error
          (ws_error ~message:"WebSocket message too large"
             ~code:"message-too-large" ~phase:"receive"
             ~body:(Tui_util.utf8_prefix text 2000) ()))
      else Ok text

type observation =
  | Frame of string
  | Completed of string * Json.t option (* frame, checkpoint *)
  | Rejected of string * error (* recovery, error *)
  | Provider_failure of error

type driver = {
  create : Json.t option -> string * string; (* message, mode *)
  observe : string -> observation;
}

(* Annotate transport delivery without dropping diagnostic fields. *)
let annotate_delivery delivery e =
  { e with reason = { e.reason with PE.delivery = Some delivery } }

(* Run a channel driver over scripted frames. Stops at completed;
   provider failure keeps the raw frame as body and known http. *)
let run_channel ?http ~driver ~frames () =
  let rec go acc = function
    | [] -> Ok (List.rev acc, None)
    | frame :: rest -> (
        match driver.observe frame with
        | Frame f -> go (f :: acc) rest
        | Completed (f, checkpoint) -> Ok (List.rev (f :: acc), checkpoint)
        | Rejected (_, e) -> Error e
        | Provider_failure e ->
            Error
              {
                e with
                reason =
                  {
                    e.reason with
                    PE.body = Some frame;
                    http = (match http with Some _ -> http | None -> e.reason.PE.http);
                  };
              })
  in
  go [] frames

(* Commit only after complete consumption: error, partial take, or
   interruption never commits. *)
type consumption = Complete | Failed | Partial | Interrupted

let commit_channel ~commits consumption =
  match consumption with Complete -> incr commits | _ -> ()

(* ---- WebSocket pool ---- *)

type fallback = Sticky | Request | Never

type pool_socket = {
  session : string;
  sent : string list ref;
  mutable closed : int;
  mutable checkpoint : Json.t option;
  mutable opened_at : int;
  mutable poisoned : bool;
}

type pool = {
  mutable now_ms : int;
  mutable sockets : pool_socket list;
  mutable sticky_http : string list;
  events : string list ref;
  fallback : fallback;
  rotate_after_ms : int option;
  connect : string -> (pool_socket, error) result;
  mutable scope_closed : bool;
}

let make_pool ?(fallback = Request) ?rotate_after_ms ~connect () =
  {
    now_ms = 0;
    sockets = [];
    sticky_http = [];
    events = ref [];
    fallback;
    rotate_after_ms;
    connect;
    scope_closed = false;
  }

let pool_event pool session kind =
  pool.events := !(pool.events) @ [ session ^ ":" ^ kind ]

let advance_clock pool ms = pool.now_ms <- pool.now_ms + ms

let close_socket pool socket =
  if socket.closed = 0 then socket.closed <- 1;
  pool.sockets <- List.filter (fun s -> s != socket) pool.sockets

let pool_close pool session =
  List.iter
    (fun s -> if s.session = session then close_socket pool s)
    (List.filter (fun s -> s.session = session) pool.sockets)

let pool_close_all pool =
  List.iter (close_socket pool) pool.sockets;
  pool.sockets <- []

let pool_close_scope pool =
  pool_close_all pool;
  pool.scope_closed <- true

type exchange = {
  id : string;
  rotate_after_ms : int option;
  driver : driver;
  frames : frame list;
  idle_timeout_ms : int option option; (* None inherit, Some None disabled *)
  request_chunk_timeout_ms : int option;
  stall_ms : int; (* simulated silence before frames *)
}

let exchange ?rotate_after_ms ?idle_timeout_ms ?request_chunk_timeout_ms
    ?(stall_ms = 0) ~id ~driver ~frames () =
  {
    id;
    rotate_after_ms;
    driver;
    frames;
    idle_timeout_ms;
    request_chunk_timeout_ms;
    stall_ms;
  }

let idle_timeout_of ex =
  match ex.idle_timeout_ms with
  | Some value -> value
  | None -> ex.request_chunk_timeout_ms

(* One pooled call. Returns frames or fallback marker. *)
let pool_run pool ~session (ex : exchange) =
  if List.mem session pool.sticky_http && pool.fallback = Sticky then
    Ok [ "fallback:" ^ ex.id ]
  else
    let existing =
      List.find_opt (fun s -> s.session = session && not s.poisoned) pool.sockets
    in
    let rotate_after =
      match pool.rotate_after_ms with Some _ as v -> v | None -> ex.rotate_after_ms
    in
    let existing =
      match (existing, rotate_after) with
      | Some socket, Some limit when pool.now_ms - socket.opened_at >= limit ->
          pool_event pool session "rotation";
          close_socket pool socket;
          None
      | other, _ -> other
    in
    let socket_result =
      match existing with
      | Some socket ->
          pool_event pool session "reuse";
          Ok socket
      | None -> (
          match pool.connect session with
          | Ok socket ->
              socket.opened_at <- pool.now_ms;
              pool.sockets <- pool.sockets @ [ socket ];
              pool_event pool session "connect";
              Ok socket
          | Error e -> Error e)
    in
    match socket_result with
    | Error e -> (
        match pool.fallback with
        | Never -> Error e
        | Sticky ->
            pool.sticky_http <- session :: pool.sticky_http;
            Ok [ "fallback:" ^ ex.id ]
        | Request -> Ok [ "fallback:" ^ ex.id ])
    | Ok socket -> (
        let checkpoint = socket.checkpoint in
        let message, _mode = ex.driver.create checkpoint in
        socket.sent := !(socket.sent) @ [ message ];
        pool_event pool session "send";
        (* idle timeout *)
        match idle_timeout_of ex with
        | Some limit when ex.stall_ms >= limit ->
            let delivery =
              if ex.frames = [] then "ambiguous" else "accepted"
            in
            socket.poisoned <- true;
            close_socket pool socket;
            Error
              (ws_error ~message:"WebSocket idle timeout" ~code:"idle-timeout"
                 ~phase:"receive" ~delivery ())
        | _ -> (
            (* binary / oversized frames *)
            let conn = make_connection () in
            let rec check_frames = function
              | [] -> Ok ()
              | frame :: rest -> (
                  match receive_frame conn frame with
                  | Error e -> Error e
                  | Ok _ -> check_frames rest)
            in
            match check_frames ex.frames with
            | Error e ->
                socket.poisoned <- true;
                close_socket pool socket;
                Error e
            | Ok () -> (
                let texts =
                  List.filter_map (function Text t -> Some t | Binary _ -> None) ex.frames
                in
                match run_channel ~driver:ex.driver ~frames:texts () with
                | Ok (frames, new_checkpoint) ->
                    socket.checkpoint <- new_checkpoint;
                    pool_event pool session "terminal";
                    Ok frames
                | Error e ->
                    (* rejected continuation: drop socket+checkpoint so
                       the retry goes in full on a new socket *)
                    socket.checkpoint <- None;
                    socket.poisoned <- true;
                    close_socket pool socket;
                    Error e)))

(* Server close handling: 1009 moves a sticky session to HTTP,
   other codes just drop the socket. *)
let pool_server_close pool ~session ~code =
  pool_close pool session;
  if code = 1009 && pool.fallback = Sticky then
    pool.sticky_http <- session :: pool.sticky_http

(* Interrupted call poisons and closes its socket. *)
let pool_interrupt pool ~session =
  List.iter
    (fun s ->
      if s.session = session then (
        s.poisoned <- true;
        close_socket pool s))
    pool.sockets

(* Serialize concurrent calls on one session: frames never
   interleave; run in submission order. *)
let pool_run_serial pool ~session exchanges =
  List.map (pool_run pool ~session) exchanges

(* Continuation frame: previous_response_id + only the new input. *)
let continuation_frame ~previous_response_id ~new_input =
  Json.Object
    [
      ("type", Json.String "response.create");
      ("previous_response_id", Json.String previous_response_id);
      ("input", new_input);
    ]

let full_frame ~input =
  Json.Object [ ("type", Json.String "response.create"); ("input", input) ]

let connect_timeout_error () =
  ws_error ~message:"WebSocket connect timeout" ~code:"connect-timeout"
    ~phase:"connect" ~delivery:"not-sent" ()
