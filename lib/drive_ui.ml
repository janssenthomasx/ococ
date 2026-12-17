(* simulation/src/frontend/{server,actions,simulation}.ts: the
   Drive ui endpoint. A loopback WebSocket JSON-RPC control server
   (role "ui", surface "terminal") exposing the core frontend
   protocol plus the terminal capture/recording methods. The TUI
   supplies the harness: capture/state/snapshot/matches read the
   live frame, execute injects type/press/enter/arrow/focus/
   click/mouse/resize actions into the app event loop and returns
   the resulting state. *)

let capabilities =
  [
    "ui.type";
    "ui.press";
    "ui.enter";
    "ui.arrow";
    "ui.focus";
    "ui.click";
    "ui.click.semantic";
    "ui.mouse";
    "ui.resize";
    "ui.matches";
    "ui.state";
    "ui.snapshot";
    "ui.capture";
    "ui.recording.finish";
    "ui.recording.pointer";
  ]

type harness = {
  capture : unit -> Json.t;
  state : unit -> Json.t;
  snapshot : unit -> Json.t;
  matches : string -> bool;
  (* method + params -> resulting state, or the action error
     message (actions.ts execute failures) *)
  execute : string -> Json.t -> (Json.t, string) result;
}

type t = {
  harness : harness;
  version : string;
  listen_fd : Unix.file_descr;
  url : string;
  mutable stopped : bool;
}

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go offset =
    if offset < Bytes.length bytes then
      go (offset + Unix.write fd bytes offset (Bytes.length bytes - offset))
  in
  go 0

let string_field obj name =
  match Json.find name obj with Some (Json.String value) -> Some value | _ -> None

let handshake t params =
  let expected = string_field params "expectedRole" in
  if expected <> Some "ui" then
    failwith
      (Printf.sprintf "Expected simulation endpoint role %s, received ui"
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
      ("role", Json.String "ui");
      ( "server",
        Json.Object
          [ ("name", Json.String "opencode"); ("version", Json.String t.version) ] );
      ( "capabilities",
        Json.Array (List.map (fun cap -> Json.String cap) capabilities) );
      ("surface", Json.String "terminal");
    ]

let handle t method_ params =
  match method_ with
  | "simulation.handshake" -> handshake t params
  | "ui.capture" -> t.harness.capture ()
  | "ui.state" -> t.harness.state ()
  | "ui.snapshot" -> t.harness.snapshot ()
  | "ui.matches" ->
      Json.Bool
        (t.harness.matches
           (Option.value (string_field params "text") ~default:""))
  | "ui.recording.finish" -> failwith "UI recording is not available"
  | ( "ui.type" | "ui.press" | "ui.enter" | "ui.arrow" | "ui.focus"
    | "ui.click" | "ui.mouse" | "ui.resize" ) as action -> (
      match t.harness.execute action params with
      | Ok state -> state
      | Error message -> failwith message)
  | other -> failwith ("Unknown simulation method: " ^ other)

let dispatch t send input =
  let respond id result =
    match id with
    | None -> ()
    | Some id ->
        send
          (Json.to_string
             (Json.Object
                [
                  ("jsonrpc", Json.String "2.0");
                  ("id", id);
                  ("result", result);
                ]))
  in
  let fail id message =
    send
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
      try respond id (handle t method_ params)
      with Failure message -> fail id message)

let parse_endpoint endpoint =
  let prefix = "ws://127.0.0.1:" in
  let plen = String.length prefix in
  if String.length endpoint <= plen || String.sub endpoint 0 plen <> prefix
  then failwith ("Invalid Drive ui endpoint: " ^ endpoint);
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
  let send_mutex = Mutex.create () in
  let send message =
    Mutex.lock send_mutex;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock send_mutex)
      (fun () -> write_all fd (Websocket.text_frame message))
  in
  let cleanup () = try Unix.close fd with Unix.Unix_error _ -> () in
  try
    let buf = Buffer.create 4096 in
    let chunk = Bytes.create 4096 in
    let rec read_headers () =
      let text = Buffer.contents buf in
      let rec find i =
        if i + 4 > String.length text then None
        else if String.sub text i 4 = "\r\n\r\n" then Some i
        else find (i + 1)
      in
      match find 0 with
      | Some i ->
          ( String.sub text 0 i,
            String.sub text (i + 4) (String.length text - i - 4) )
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
      | Websocket.Ping -> write_all fd (Websocket.pong_frame frame.payload)
      | Websocket.Close -> raise Exit
      | Websocket.Text | Websocket.Binary | Websocket.Continuation ->
          Buffer.add_string fragment frame.payload;
          if frame.fin then begin
            let message = Buffer.contents fragment in
            Buffer.clear fragment;
            dispatch t send message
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

let start ~endpoint ~version harness =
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
      harness;
      version;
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
  try Unix.close t.listen_fd with Unix.Unix_error _ -> ()
