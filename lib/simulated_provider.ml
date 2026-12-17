(* simulation/src/backend/simulated-provider.ts + openai.ts +
   control-server.ts: the DRIVE backend endpoint. A loopback
   WebSocket JSON-RPC control server (simulation.handshake,
   llm.attach/pending/chunk/finish/disconnect,
   tool.attach/update/finish/fail) drives the scripted model:
   provider requests to the OpenAI chat endpoint become pending
   invocations (inv_N) notified to the attached controller as
   llm.request, and driver items stream back as OpenAI Chat SSE
   terminated by [DONE]. Simulated tools registered by
   tool.attach invoke over the same socket (tool_N,
   tool.invocation / tool.cancel notifications). *)

let capabilities =
  [
    "llm.attach";
    "llm.chunk";
    "llm.finish";
    "llm.disconnect";
    "llm.pending";
    "llm.request";
    "llm.tool-input-delta";
    "tool.attach";
    "tool.update";
    "tool.finish";
    "tool.fail";
    "tool.invocation";
    "tool.cancel";
  ]

let openai_url = "https://api.openai.com/v1/chat/completions"

type event = Item of Json.t | Finish of string | Disconnected

type invocation = {
  id : string;
  url : string;
  body : Json.t;
  events : event Queue.t;
  cond : Condition.t;
}

type client = {
  fd : Unix.file_descr;
  send_mutex : Mutex.t;
  mutable closed : bool;
}

type tool_invocation = {
  tool_id : string;
  notification : Json.t;
  progress : Json.t -> unit;
  mutable update : (int * string) option;
  mutable completion : (Json.t * Json.t list, string) result option;
  cond : Condition.t;
}

type t = {
  version : string;
  mutex : Mutex.t;
  mutable counter : int;
  mutable tool_counter : int;
  pending : (string, invocation) Hashtbl.t;
  mutable pending_order : string list;
  mutable controller : client option;
  mutable tool_controller : client option;
  mutable registrations : Json.t list;
  mutable generation : int;
  tool_pending : (string, tool_invocation) Hashtbl.t;
  mutable tool_order : string list;
  completed : (string, string) Hashtbl.t;
  mutable completed_order : string list;
  listen_fd : Unix.file_descr;
  url : string;
  mutable stopped : bool;
}

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + written)
  in
  go 0

let max_outbound_bytes = 64 * 1024 * 1024

let send_text client message =
  if String.length message > max_outbound_bytes then
    failwith
      (Printf.sprintf "Simulation outbound queue exceeds %d bytes"
         max_outbound_bytes);
  Mutex.lock client.send_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock client.send_mutex)
    (fun () ->
      if client.closed then failwith "Simulation control socket is not open";
      write_all client.fd (Websocket.text_frame message))

let notify client method_ params =
  send_text client
    (Json.to_string
       (Json.Object
          [
            ("jsonrpc", Json.String "2.0");
            ("method", Json.String method_);
            ("params", params);
          ]))

let invocation_json (inv : invocation) =
  Json.Object
    [
      ("id", Json.String inv.id);
      ("url", Json.String inv.url);
      ("body", inv.body);
    ]

let with_lock t f =
  Mutex.lock t.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mutex) f

(* ---- validation helpers (protocol/src/simulation.ts Backend) ---- *)

let provider_safe name =
  let n = String.length name in
  n >= 1 && n <= 64
  && (let c = name.[0] in
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))
  &&
  let rec go i =
    i >= n
    ||
    let c = name.[i] in
    ((c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c = '_' || c = '-')
    && go (i + 1)
  in
  go 1

let string_field obj name =
  match Json.find name obj with Some (Json.String value) -> Some value | _ -> None

let exposed_tool_name registration =
  match string_field registration "name" with
  | None -> ""
  | Some name -> (
      match Json.find "options" registration with
      | Some options -> (
          match string_field options "namespace" with
          | Some namespace ->
              String.map (fun c -> if c = '.' then '_' else c) namespace
              ^ "_" ^ name
          | None -> name)
      | None -> name)

let validate_tools tools =
  List.iter
    (fun tool ->
      (match string_field tool "name" with
      | Some name when provider_safe name -> ()
      | _ -> failwith "simulated tool names must be provider-safe");
      (match Json.find "options" tool with
      | Some options -> (
          match string_field options "namespace" with
          | Some namespace
            when not
                   (List.for_all provider_safe
                      (String.split_on_char '.' namespace)) ->
              failwith
                "simulated tool namespaces must contain provider-safe \
                 segments"
          | _ -> ())
      | None -> ());
      if
        string_field tool "name" = Some "execute"
        && (match Json.find "options" tool with
           | Some options ->
               string_field options "namespace" = None
               && Json.find "codemode" options = Some (Json.Bool false)
           | None -> false)
      then failwith "direct simulated tool name \"execute\" is reserved")
    tools;
  let names = List.map exposed_tool_name tools in
  if List.exists (fun name -> not (provider_safe name)) names then
    failwith
      "simulated tool names including namespaces must be provider-safe";
  let seen = Hashtbl.create 16 in
  List.iter
    (fun name ->
      if Hashtbl.mem seen name then
        failwith "simulated tool registrations must have unique exposed names";
      Hashtbl.add seen name ())
    names

let rec canonical = function
  | Json.Object fields ->
      let fields =
        List.sort (fun (a, _) (b, _) -> String.compare a b) fields
      in
      Json.Object (List.map (fun (k, v) -> (k, canonical v)) fields)
  | Json.Array items -> Json.Array (List.map canonical items)
  | other -> other

let fingerprint value = Json.to_string (canonical value)

(* ---- driver operations ---- *)

let require_invocation t id =
  match Hashtbl.find_opt t.pending id with
  | Some inv -> inv
  | None ->
      failwith
        ("Simulated provider invocation not found or already finished: " ^ id)

let remove_invocation t id =
  Hashtbl.remove t.pending id;
  t.pending_order <- List.filter (fun other -> other <> id) t.pending_order

let push_event inv event =
  Queue.add event inv.events;
  Condition.broadcast inv.cond

let pending_list t =
  List.filter_map (fun id -> Hashtbl.find_opt t.pending id) t.pending_order

let registrations t = with_lock t (fun () -> t.registrations)

(* Registration snapshot with its generation: a tool definition
   captured for a step must fail if tool.attach replaced the
   registrations before the call runs (invoke generation check in
   simulated-provider.ts). *)
let registrations_snapshot t =
  with_lock t (fun () -> (t.generation, t.registrations))

let require_tool_controller t client =
  if t.tool_controller <> Some client then
    failwith "Drive tool controller is not attached"

let require_tool t client id =
  require_tool_controller t client;
  match Hashtbl.find_opt t.tool_pending id with
  | Some inv -> inv
  | None ->
      failwith
        ("Simulated tool invocation not found or already finished: " ^ id)

let settle_tool t client id completion =
  with_lock t (fun () ->
      require_tool_controller t client;
      let print = fingerprint completion in
      match Hashtbl.find_opt t.tool_pending id with
      | None ->
          if Hashtbl.find_opt t.completed id = Some print then ()
          else
            failwith
              ("Simulated tool invocation not found or already finished: "
              ^ id)
      | Some inv ->
          Hashtbl.remove t.tool_pending id;
          t.tool_order <- List.filter (fun other -> other <> id) t.tool_order;
          Hashtbl.replace t.completed id print;
          t.completed_order <- t.completed_order @ [ id ];
          while List.length t.completed_order > 256 do
            match t.completed_order with
            | oldest :: rest ->
                Hashtbl.remove t.completed oldest;
                t.completed_order <- rest
            | [] -> ()
          done;
          inv.completion <-
            Some
              (match Json.find "type" completion with
              | Some (Json.String "success") -> (
                  match Json.find "output" completion with
                  | Some output ->
                      let structured =
                        Option.value (Json.find "structured" output)
                          ~default:Json.Null
                      in
                      let content =
                        match Json.find "content" output with
                        | Some (Json.Array parts) ->
                            List.map
                              (fun part ->
                                match string_field part "type" with
                                | Some "file" ->
                                    let mime =
                                      Option.value (string_field part "mime")
                                        ~default:""
                                    in
                                    let data =
                                      Option.value (string_field part "data")
                                        ~default:""
                                    in
                                    Json.Object
                                      ([
                                         ("type", Json.String "file");
                                         ( "uri",
                                           Json.String
                                             ("data:" ^ mime ^ ";base64,"
                                            ^ data) );
                                         ("mime", Json.String mime);
                                       ]
                                      @
                                      match string_field part "name" with
                                      | Some name ->
                                          [ ("name", Json.String name) ]
                                      | None -> [])
                                | _ -> part)
                              parts
                        | _ -> []
                      in
                      Ok (structured, content)
                  | None -> Ok (Json.Null, []))
              | _ ->
                  Error
                    (Option.value (string_field completion "message")
                       ~default:""));
          Condition.broadcast inv.cond)

(* Invoke a simulated tool; blocks until tool.finish/tool.fail or
   cancellation. The notification is replayed to a reconnecting
   controller by tool.attach. *)
let invoke_tool t ~name ~input ~session_id ~agent ~message_id ~call_id
    ~progress ?(generation = None) () =
  let inv =
    with_lock t (fun () ->
        (match generation with
         | Some expected when expected <> t.generation ->
             failwith
               ("Simulated tool registration is no longer active: " ^ name)
         | _ -> ());
        t.tool_counter <- t.tool_counter + 1;
        let id = Printf.sprintf "tool_%d" t.tool_counter in
        let notification =
          Json.Object
            [
              ("id", Json.String id);
              ("name", Json.String name);
              ("input", input);
              ( "context",
                Json.Object
                  [
                    ("sessionID", Json.String session_id);
                    ("agent", Json.String agent);
                    ("messageID", Json.String message_id);
                    ("id", Json.String call_id);
                  ] );
            ]
        in
        let inv =
          {
            tool_id = id;
            notification;
            progress;
            update = None;
            completion = None;
            cond = Condition.create ();
          }
        in
        Hashtbl.replace t.tool_pending id inv;
        t.tool_order <- t.tool_order @ [ id ];
        (match t.tool_controller with
        | Some client when not client.closed ->
            ignore (notify client "tool.invocation" notification)
        | _ -> ());
        inv)
  in
  with_lock t (fun () ->
      while inv.completion = None do
        Condition.wait inv.cond t.mutex
      done;
      Option.get inv.completion)

let cancel_tool t id =
  with_lock t (fun () ->
      match Hashtbl.find_opt t.tool_pending id with
      | None -> ()
      | Some inv ->
          Hashtbl.remove t.tool_pending id;
          t.tool_order <- List.filter (fun other -> other <> id) t.tool_order;
          inv.completion <- Some (Error "interrupted");
          Condition.broadcast inv.cond;
          match t.tool_controller with
          | Some client when not client.closed ->
              ignore
                (notify client "tool.cancel"
                   (Json.Object
                      [
                        ("id", Json.String id);
                        ("reason", Json.String "interrupted");
                      ]))
          | _ -> ())

(* ---- OpenAI route (openai.ts chunkOf / sseBody) ---- *)

let chunk_of item =
  let delta fields =
    Json.Object
      [ ("choices", Json.Array [ Json.Object [ ("delta", Json.Object fields) ] ]) ]
  in
  match string_field item "type" with
  | Some "textDelta" ->
      delta
        [ ("content", Json.String (Option.value (string_field item "text") ~default:"")) ]
  | Some "reasoningDelta" ->
      delta
        [
          ( "reasoning_content",
            Json.String (Option.value (string_field item "text") ~default:"") );
        ]
  | Some "toolInputStart" ->
      delta
        [
          ( "tool_calls",
            Json.Array
              [
                Json.Object
                  [
                    ( "index",
                      Option.value (Json.find "index" item) ~default:(Json.Number "0") );
                    ( "id",
                      Json.String (Option.value (string_field item "id") ~default:"") );
                    ( "function",
                      Json.Object
                        [
                          ( "name",
                            Json.String
                              (Option.value (string_field item "name") ~default:"") );
                          ("arguments", Json.String "");
                        ] );
                  ];
              ] );
        ]
  | Some "toolInputDelta" ->
      delta
        [
          ( "tool_calls",
            Json.Array
              [
                Json.Object
                  [
                    ( "index",
                      Option.value (Json.find "index" item) ~default:(Json.Number "0") );
                    ( "function",
                      Json.Object
                        [
                          ( "arguments",
                            Json.String
                              (Option.value (string_field item "text") ~default:"") );
                        ] );
                  ];
              ] );
        ]
  | Some "toolCall" ->
      delta
        [
          ( "tool_calls",
            Json.Array
              [
                Json.Object
                  [
                    ( "index",
                      Option.value (Json.find "index" item) ~default:(Json.Number "0") );
                    ( "id",
                      Json.String (Option.value (string_field item "id") ~default:"") );
                    ( "function",
                      Json.Object
                        [
                          ( "name",
                            Json.String
                              (Option.value (string_field item "name") ~default:"") );
                          ( "arguments",
                            Json.String
                              (Json.to_string
                                 (Option.value (Json.find "input" item)
                                    ~default:Json.Null)) );
                        ] );
                  ];
              ] );
        ]
  | Some "raw" -> Option.value (Json.find "chunk" item) ~default:Json.Null
  | _ -> item

let finish_wire = function
  | "tool-calls" -> "tool_calls"
  | "content-filter" -> "content_filter"
  | other -> other

let frame payload = "data: " ^ Json.to_string payload ^ "\n\n"

(* Stream one provider request through the driver. Blocks the
   calling thread until llm.finish / llm.disconnect. *)
let stream t ~url ~body ~on_chunk =
  let inv =
    with_lock t (fun () ->
        t.counter <- t.counter + 1;
        let inv =
          {
            id = Printf.sprintf "inv_%d" t.counter;
            url;
            body;
            events = Queue.create ();
            cond = Condition.create ();
          }
        in
        Hashtbl.replace t.pending inv.id inv;
        t.pending_order <- t.pending_order @ [ inv.id ];
        (match t.controller with
        | Some client when not client.closed ->
            ignore (notify client "llm.request" (invocation_json inv))
        | _ -> ());
        inv)
  in
  let cleanup () = with_lock t (fun () -> remove_invocation t inv.id) in
  let rec loop () =
    let event =
      with_lock t (fun () ->
          while Queue.is_empty inv.events do
            Condition.wait inv.cond t.mutex
          done;
          Queue.pop inv.events)
    in
    match event with
    | Item item ->
        on_chunk (frame (chunk_of item));
        loop ()
    | Finish reason ->
        on_chunk
          (frame
             (Json.Object
                [
                  ( "choices",
                    Json.Array
                      [
                        Json.Object
                          [
                            ("delta", Json.Object []);
                            ("finish_reason", Json.String (finish_wire reason));
                          ];
                      ] );
                ]));
        on_chunk "data: [DONE]\n\n";
        cleanup ();
        Ok ()
    | Disconnected ->
        cleanup ();
        Error "Simulated model provider disconnected"
  in
  loop ()

let stream_openai t ~url ~body_text ~on_chunk =
  match Json.parse body_text with
  | Error _ -> Error "Simulation received an invalid OpenAI request body"
  | Ok body -> stream t ~url ~body ~on_chunk

(* ---- JSON-RPC dispatch ---- *)

let handshake t params =
  let expected = string_field params "expectedRole" in
  if expected <> Some "backend" then
    failwith
      (Printf.sprintf "Expected simulation endpoint role %s, received backend"
         (Option.value expected ~default:""));
  let offered =
    match Json.find "offeredVersions" params with
    | Some (Json.Array versions) -> versions
    | _ -> []
  in
  if not (List.mem (Json.Number "1") offered) then
    failwith "No mutually supported simulation protocol version";
  let required =
    match Json.find "requiredCapabilities" params with
    | Some (Json.Array caps) ->
        List.filter_map (function Json.String cap -> Some cap | _ -> None) caps
    | _ -> []
  in
  let missing =
    List.filter (fun cap -> not (List.mem cap capabilities)) required
  in
  if missing <> [] then
    failwith
      ("Simulation endpoint is missing required capabilities: "
      ^ String.concat ", " missing);
  Json.Object
    [
      ("protocolVersion", Json.Number "1");
      ("role", Json.String "backend");
      ( "server",
        Json.Object
          [ ("name", Json.String "opencode"); ("version", Json.String t.version) ] );
      ( "capabilities",
        Json.Array (List.map (fun cap -> Json.String cap) capabilities) );
    ]

let attached = Json.Object [ ("attached", Json.Bool true) ]
let ok_result = Json.Object [ ("ok", Json.Bool true) ]

let handle t client method_ params =
  match method_ with
  | "simulation.handshake" -> handshake t params
  | "llm.attach" ->
      if client.closed then
        failwith "Drive controller disconnected before attachment";
      let pending =
        with_lock t (fun () ->
            t.controller <- Some client;
            pending_list t)
      in
      List.iter
        (fun inv -> notify client "llm.request" (invocation_json inv))
        pending;
      attached
  | "llm.pending" ->
      let pending = with_lock t (fun () -> pending_list t) in
      Json.Object
        [ ("invocations", Json.Array (List.map invocation_json pending)) ]
  | "llm.chunk" -> (
      let id = Option.value (string_field params "id") ~default:"" in
      let items =
        match Json.find "items" params with
        | Some (Json.Array items) -> items
        | _ -> []
      in
      with_lock t (fun () ->
          let inv = require_invocation t id in
          List.iter (fun item -> push_event inv (Item item)) items);
      ok_result)
  | "llm.finish" ->
      let id = Option.value (string_field params "id") ~default:"" in
      let reason =
        Option.value (string_field params "reason") ~default:"stop"
      in
      if
        not
          (List.mem reason [ "stop"; "tool-calls"; "length"; "content-filter" ])
      then failwith ("Invalid finish reason: " ^ reason);
      with_lock t (fun () ->
          let inv = require_invocation t id in
          remove_invocation t id;
          push_event inv (Finish reason));
      ok_result
  | "llm.disconnect" ->
      let id = Option.value (string_field params "id") ~default:"" in
      with_lock t (fun () ->
          let inv = require_invocation t id in
          remove_invocation t id;
          push_event inv Disconnected);
      ok_result
  | "tool.attach" ->
      let tools =
        match Json.find "tools" params with
        | Some (Json.Array tools) -> tools
        | _ -> []
      in
      validate_tools tools;
      if client.closed then
        failwith "Drive tool controller disconnected before attachment";
      let replay =
        with_lock t (fun () ->
            (match t.tool_controller with
            | Some other when other <> client && not other.closed ->
                failwith "Another Drive tool controller is already attached"
            | _ -> ());
            let replay = t.tool_controller <> Some client in
            if
              replay && Hashtbl.length t.tool_pending > 0
              && fingerprint (Json.Array t.registrations)
                 <> fingerprint (Json.Array tools)
            then
              failwith
                "A reconnecting Drive tool controller must settle pending \
                 invocations before replacing tools";
            t.tool_controller <- Some client;
            t.registrations <- tools;
            t.generation <- t.generation + 1;
            if replay then
              List.filter_map
                (fun id -> Hashtbl.find_opt t.tool_pending id)
                t.tool_order
            else [])
      in
      List.iter
        (fun inv -> notify client "tool.invocation" inv.notification)
        replay;
      attached
  | "tool.update" ->
      let id = Option.value (string_field params "id") ~default:"" in
      let sequence =
        match Json.find "sequence" params with
        | Some value -> Option.value (Json.as_int value) ~default:(-1)
        | None -> -1
      in
      let update =
        Option.value (Json.find "update" params) ~default:(Json.Object [])
      in
      let progress =
        with_lock t (fun () ->
            let inv = require_tool t client id in
            let print = fingerprint update in
            (match inv.update with
            | Some (applied, applied_print)
              when applied = sequence && applied_print = print ->
                ()
            | Some (applied, _) when applied = sequence ->
                failwith
                  (Printf.sprintf
                     "Simulated tool update sequence %d was reused with \
                      different progress"
                     sequence)
            | _ ->
                let expected =
                  match inv.update with
                  | None -> 0
                  | Some (applied, _) -> applied + 1
                in
                if sequence <> expected then
                  failwith
                    (Printf.sprintf
                       "Expected simulated tool update sequence %d, received %d"
                       expected sequence);
                inv.update <- Some (sequence, print));
            inv.progress)
      in
      progress update;
      ok_result
  | "tool.finish" ->
      let id = Option.value (string_field params "id") ~default:"" in
      let output =
        Option.value (Json.find "output" params) ~default:(Json.Object [])
      in
      settle_tool t client id
        (Json.Object
           [ ("type", Json.String "success"); ("output", output) ]);
      ok_result
  | "tool.fail" ->
      let id = Option.value (string_field params "id") ~default:"" in
      let message = Option.value (string_field params "message") ~default:"" in
      settle_tool t client id
        (Json.Object
           [ ("type", Json.String "failure"); ("message", Json.String message) ]);
      ok_result
  | other -> failwith ("Unknown simulation method: " ^ other)

let dispatch t client input =
  let respond id result =
    match id with
    | None -> ()
    | Some id ->
        send_text client
          (Json.to_string
             (Json.Object
                [
                  ("jsonrpc", Json.String "2.0");
                  ("id", id);
                  ("result", result);
                ]))
  in
  let fail id message =
    send_text client
      (Json.to_string
         (Json.Object
            [
              ("jsonrpc", Json.String "2.0");
              ("id", Option.value id ~default:Json.Null);
              ( "error",
                Json.Object
                  [
                    ("code", Json.Number "-32000");
                    ("message", Json.String message);
                  ] );
            ]))
  in
  match Json.parse input with
  | Error error -> fail None error.Json.message
  | Ok request -> (
      let id = Json.find "id" request in
      let method_ = Option.value (string_field request "method") ~default:"" in
      let params =
        Option.value (Json.find "params" request) ~default:(Json.Object [])
      in
      try respond id (handle t client method_ params)
      with Failure message -> fail id message)

(* ---- control server (control-server.ts) ---- *)

let parse_endpoint endpoint =
  let prefix = "ws://127.0.0.1:" in
  let plen = String.length prefix in
  if String.length endpoint <= plen || String.sub endpoint 0 plen <> prefix
  then failwith ("Invalid Drive backend endpoint: " ^ endpoint);
  let rest = String.sub endpoint plen (String.length endpoint - plen) in
  let port_text =
    match String.index_opt rest '/' with
    | Some i -> String.sub rest 0 i
    | None -> rest
  in
  int_of_string port_text

let header_value headers name =
  let lower = String.lowercase_ascii in
  List.find_map
    (fun line ->
      match String.index_opt line ':' with
      | Some i
        when lower (String.trim (String.sub line 0 i)) = lower name ->
          Some
            (String.trim
               (String.sub line (i + 1) (String.length line - i - 1)))
      | _ -> None)
    headers

let serve_client t fd =
  let client = { fd; send_mutex = Mutex.create (); closed = false } in
  let cleanup () =
    client.closed <- true;
    with_lock t (fun () ->
        if t.controller = Some client then t.controller <- None;
        if t.tool_controller = Some client then t.tool_controller <- None);
    (try Unix.close fd with Unix.Unix_error _ -> ())
  in
  try
    (* HTTP upgrade handshake *)
    let buf = Buffer.create 4096 in
    let chunk = Bytes.create 4096 in
    let rec read_headers () =
      let text = Buffer.contents buf in
      match
        let rec find i =
          if i + 4 > String.length text then None
          else if String.sub text i 4 = "\r\n\r\n" then Some i
          else find (i + 1)
        in
        find 0
      with
      | Some i -> (String.sub text 0 i, String.sub text (i + 4) (String.length text - i - 4))
      | None ->
          if Buffer.length buf > 65536 then failwith "handshake too large";
          let n = Unix.read fd chunk 0 (Bytes.length chunk) in
          if n = 0 then failwith "closed during handshake";
          Buffer.add_subbytes buf chunk 0 n;
          read_headers ()
    in
    let headers_text, leftover = read_headers () in
    let headers = String.split_on_char '\n' headers_text in
    (match header_value headers "sec-websocket-key" with
    | Some key -> write_all fd (Websocket.handshake_response key)
    | None -> failwith "missing Sec-WebSocket-Key");
    let parser = Websocket.make_parser () in
    let fragment = Buffer.create 1024 in
    let handle_frame (frame : Websocket.frame) =
      match frame.opcode with
      | Websocket.Ping ->
          Mutex.lock client.send_mutex;
          Fun.protect
            ~finally:(fun () -> Mutex.unlock client.send_mutex)
            (fun () -> write_all fd (Websocket.pong_frame frame.payload))
      | Websocket.Close -> raise Exit
      | Websocket.Text | Websocket.Binary | Websocket.Continuation ->
          Buffer.add_string fragment frame.payload;
          if frame.fin then begin
            let message = Buffer.contents fragment in
            Buffer.clear fragment;
            dispatch t client message
          end
      | _ -> ()
    in
    let feed data =
      match Websocket.feed parser data with
      | Websocket.Frames frames -> List.iter handle_frame frames
      | Websocket.Protocol_error _ ->
          write_all fd (Websocket.close_frame 1002);
          raise Exit
    in
    if leftover <> "" then feed leftover;
    let rec loop () =
      let n = Unix.read fd chunk 0 (Bytes.length chunk) in
      if n = 0 then ()
      else begin
        feed (Bytes.sub_string chunk 0 n);
        loop ()
      end
    in
    loop ();
    cleanup ()
  with _ -> cleanup ()

let start ~endpoint ~version =
  let port = parse_endpoint endpoint in
  let listen_fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.set_close_on_exec listen_fd;
  Unix.setsockopt listen_fd Unix.SO_REUSEADDR true;
  Unix.bind listen_fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen listen_fd 16;
  let actual_port =
    match Unix.getsockname listen_fd with
    | Unix.ADDR_INET (_, actual) -> actual
    | _ -> port
  in
  let t =
    {
      version;
      mutex = Mutex.create ();
      counter = 0;
      tool_counter = 0;
      pending = Hashtbl.create 16;
      pending_order = [];
      controller = None;
      tool_controller = None;
      registrations = [];
      generation = 0;
      tool_pending = Hashtbl.create 16;
      tool_order = [];
      completed = Hashtbl.create 16;
      completed_order = [];
      listen_fd;
      url = Printf.sprintf "ws://127.0.0.1:%d" actual_port;
      stopped = false;
    }
  in
  ignore
    (Thread.create
       (fun () ->
         while not t.stopped do
           match
             (try Some (Unix.accept ~cloexec:true listen_fd) with Unix.Unix_error _ -> None)
           with
           | Some (fd, _) -> ignore (Thread.create (serve_client t) fd)
           | None -> Thread.delay 0.05
         done)
       ());
  t

let url t = t.url

let stop t =
  t.stopped <- true;
  (try Unix.close t.listen_fd with Unix.Unix_error _ -> ())

(* Process-global instance started from the DRIVE manifest. *)
let current : t option ref = ref None
let current_mutex = Mutex.create ()

let current_opt () =
  Mutex.lock current_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock current_mutex)
    (fun () -> !current)

let ensure_started ?(version = "2.5.1") () =
  Mutex.lock current_mutex;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock current_mutex)
    (fun () ->
      match !current with
      | Some t -> t
      | None -> (
          match Drive_manifest.resolve () with
          | Error error -> failwith error.Drive_manifest.message
          | Ok manifest ->
              let t = start ~endpoint:manifest.backend ~version in
              Printf.eprintf "opencode drive backend websocket: %s\n%!" t.url;
              current := Some t;
              t))
