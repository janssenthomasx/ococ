(* The link over Iroh, 1:1 semantic replica of opencode
   (packages/core/src/machine/iroh.ts + iroh-binding.ts).

   The same handshake and frames as over the WebSocket route, on one
   bidirectional QUIC stream to the home's endpoint, whose key is the
   home key, so its endpoint id is the [home] of every join string.
   Each message the WebSocket route carries as one binary message is a
   2-byte big-endian length and the message here. Iroh's own
   keep-alive (every 5 s) and idle timeout (30 s) take the place of
   the route's ping: a dead peer is noticed within 30 s, where the
   route takes 30 to 60.

   The QUIC endpoint itself is the native @number0/iroh binding, an
   optional dependency with no build for some platforms (Intel Macs).
   There is no OCaml build of it, so [load_binding] answers [None]
   here exactly as the original does on a platform without one, and
   links keep coming over WebSockets only; everything above the
   stream (carrier framing, relay configuration, admission,
   handshake budget, describe/route selection, hello-refused flush)
   is the original's, ready for a binding. *)

let alpn = "opencode-link/1"

(* How much one read asks the binding for: it copies every byte
   through a JavaScript array, so reads stay this size. *)
let chunk = 64 * 1024

(* As on the WebSocket route: handshakes in progress at once, and how
   long a stranger may take to open its stream. *)
let max_handshakes = 32
let deadline_s = 10.0

(* As on the WebSocket route: how long a send waits on a peer that
   reads nothing before the connection is dropped. *)
let stall_s = 60.0

(* As on the WebSocket route: how long hello-refused waits for the
   peer to acknowledge the stream before closing. *)
let closing_s = 5.0

(* The WebSocket route's close: policy violation, no reason, for every
   connection the home ends. *)
let close_code = 1008

let keep_alive_s = 5.0
let idle_timeout_s = 30.0

(* Custom Iroh relay server URLs (http:// or https://), [false] or []
   to disable relays (direct UDP only), or [None] to use n0's public
   relays. *)
type relays = string list option

type binding = {
  (* Binds the home endpoint; [None] when there is no Iroh build for
     this platform. *)
  available : bool;
}

let load_binding () : binding option = None

let no_binding_error = "no Iroh build for this platform"

(* What [listen] asks the endpoint builder to do, in order. Kept as
   data so the configuration is the original's even where no binding
   can run it: applyN0() must precede relayMode(), because
   Endpoint.builder() starts empty without a crypto provider or pkarr
   discovery, and calling applyN0() afterwards silently overwrites
   the custom relay map with n0 defaults. *)
type builder_step =
  | Apply_minimal
  | Bind_addr of string
  | Apply_n0_disable_relay
  | Apply_n0
  | Relay_mode_custom of string list
  | Secret_key
  | Alpns of string list

let configure_builder ~offline (relays : relays) =
  if offline then [ Apply_minimal; Bind_addr "127.0.0.1:0" ]
  else
    match relays with
    | Some [] -> [ Apply_n0_disable_relay ]
    | Some urls -> [ Apply_n0; Relay_mode_custom urls ]
    | None -> [ Apply_n0 ]

let builder_plan ~offline relays =
  configure_builder ~offline relays @ [ Secret_key; Alpns [ alpn ] ]

(* Records whether this home's Iroh endpoint uses n0's public relays
   or custom relay servers (machines.configureRelays in listen). *)
let relay_mode_of ~offline (relays : relays) =
  if (not offline) && match relays with Some (_ :: _) -> true | _ -> false
  then Machine_link.Custom_relays
  else Machine_link.Public_relays

(* The home endpoint's id is the home key, the [home] of every join
   string. *)
let endpoint_id (identity : Machine_link.identity) =
  Machine_link.base64url_encode identity.public_key

type path = { is_relay : bool; rtt_ms : float; is_selected : bool }

(* Iroh selects one path per remote key, not per connection: when a
   worker dials again while its old connection is still open (a
   restart, or a redial before the idle timeout), the old connection's
   path stays selected and the home never selects one on the new
   connection. Fall back to direct before relayed, then the lowest
   round trip. *)
let describe paths =
  let chosen =
    match List.find_opt (fun path -> path.is_selected) paths with
    | Some path -> Some path
    | None ->
        List.sort
          (fun a b ->
            match
              compare (if a.is_relay then 1 else 0) (if b.is_relay then 1 else 0)
            with
            | 0 -> compare a.rtt_ms b.rtt_ms
            | order -> order)
          paths
        |> (function [] -> None | path :: _ -> Some path)
  in
  Json.Object
    ([ ("type", Json.String "iroh") ]
    @
    match chosen with
    | None -> []
    | Some path ->
        [
          ( "route",
            Json.Object
              [
                ( "path",
                  Json.String (if path.is_relay then "relayed" else "direct") );
                ("rtt", Json.Number (string_of_float path.rtt_ms));
              ] );
        ])

(* One bidirectional stream as the link's carrier, either side of it:
   each message is its 2-byte big-endian length and its bytes. What
   is held unread is at most one read past the message being read.
   [drop] ends the connection, which the reader then sees as the
   carrier closing. [read] returns the next chunk (at most [chunk]
   bytes asked for), [""] at end of stream. *)
let carrier ~read ~write ~drop ?paths () : Machine_link.carrier =
  let held = ref "" in
  let offset = ref 0 in
  let fill length =
    let rec go () =
      if String.length !held - !offset >= length then true
      else
        let piece = try read chunk with _ -> "" in
        if piece = "" then false
        else begin
          if !offset > 0 then begin
            held :=
              String.sub !held !offset (String.length !held - !offset);
            offset := 0
          end;
          held := !held ^ piece;
          go ()
        end
    in
    go ()
  in
  {
    Machine_link.send =
      (fun message ->
        (* A send that fails or stalls past [stall_s] drops the
           connection; the reader then sees the carrier closing. *)
        let length = String.length message in
        let framed = Bytes.create (2 + length) in
        Bytes.set framed 0 (Char.chr ((length lsr 8) land 0xff));
        Bytes.set framed 1 (Char.chr (length land 0xff));
        Bytes.blit_string message 0 framed 2 length;
        let bytes = Bytes.to_string framed in
        let done_ = ref false in
        let failed = ref false in
        let mutex = Mutex.create () in
        let condition = Condition.create () in
        let _writer =
          Thread.create
            (fun () ->
              (try write bytes with _ -> failed := true);
              Mutex.lock mutex;
              done_ := true;
              Condition.signal condition;
              Mutex.unlock mutex)
            ()
        in
        let deadline = Unix.gettimeofday () +. stall_s in
        Mutex.lock mutex;
        let rec wait () =
          if !done_ then true
          else
            let remaining = deadline -. Unix.gettimeofday () in
            if remaining <= 0. then false
            else begin
              (* Condition has no timed wait; poll in slices. *)
              Mutex.unlock mutex;
              Thread.yield ();
              Thread.delay (min 0.001 remaining);
              Mutex.lock mutex;
              wait ()
            end
        in
        let finished = wait () in
        Mutex.unlock mutex;
        if (not finished) || !failed then drop ());
    receive =
      (fun () ->
        if not (fill 2) then None
        else
          let length =
            (Char.code !held.[!offset] lsl 8)
            lor Char.code !held.[!offset + 1]
          in
          if not (fill (2 + length)) then None
          else begin
            let message = String.sub !held (!offset + 2) length in
            offset := !offset + 2 + length;
            if !offset = String.length !held then begin
              held := "";
              offset := 0
            end;
            Some message
          end);
    describe =
      (match paths with
       | None -> Some (fun () -> describe [])
       | Some paths -> Some (fun () -> describe (paths ())));
  }

(* A stream over a plain file descriptor (the shape a binding stream
   takes once opened): reads ask for [chunk] bytes, writes go out
   whole, [drop] closes. *)
let carrier_of_fd fd ?paths () =
  let closed = ref false in
  carrier
    ~read:(fun count ->
      if !closed then ""
      else
        let buffer = Bytes.create count in
        match Unix.read fd buffer 0 count with
        | 0 -> ""
        | n -> Bytes.sub_string buffer 0 n)
    ~write:(fun bytes ->
      let rec go offset =
        if offset < String.length bytes then
          let written =
            Unix.write fd (Bytes.of_string bytes) offset
              (String.length bytes - offset)
          in
          go (offset + written)
      in
      go 0)
    ~drop:(fun () ->
      if not !closed then begin
        closed := true;
        try Unix.close fd with _ -> ()
      end)
    ?paths ()

let handshakes_in_progress = ref 0
let handshakes_mutex = Mutex.create ()

(* One connection, from its QUIC handshake to the end of its link, as
   the WebSocket route serves an upgrade. [admit] is asked before
   each connection, as the route reads its flag on each upgrade; a
   refused or over-budget connection is refused before any stream is
   read. [flush] finishes the send side and waits for the peer to
   acknowledge it (bounded by [closing_s] at the binding), so a
   hello-refused hint reaches an authenticated worker whose hello was
   rejected. *)
let serve_stream ?persist ?budgets registry ~admit ~carrier ~flush =
  if not (admit ()) then None
  else begin
    Mutex.lock handshakes_mutex;
    let admitted = !handshakes_in_progress < max_handshakes in
    if admitted then incr handshakes_in_progress;
    Mutex.unlock handshakes_mutex;
    if not admitted then None
    else
      let refused = ref false in
      let result =
        try
          Ok
            (Machine_link.serve ?persist ?budgets
               ~hello_refused:(fun () -> refused := true)
               registry carrier)
        with exn -> Error exn
      in
      Mutex.lock handshakes_mutex;
      decr handshakes_in_progress;
      Mutex.unlock handshakes_mutex;
      match result with
      | Ok connection -> Some connection
      | Error _ ->
          if !refused then (try flush () with _ -> ());
          None
  end

(* ---------- the binding endpoint (iroh.ts over @number0/iroh) ----------

   The native binding's shapes, as data: an endpoint accepts
   incomings, an incoming is refused or accepted into a connecting
   handshake, a connection opens one bidirectional stream, reports
   its paths, and closes with a code. A platform with a binding
   supplies these; [load_binding] above is [None] where there is no
   build, exactly as the original's optional dependency. The
   original's Testing reference injects [load] the same way. *)
type stream = {
  read : int -> string;
  write_all : string -> unit;
  finish : unit -> unit;
  stopped : unit -> unit;
}

type connection = {
  accept_bi : unit -> stream;
  paths : unit -> path list;
  close : int -> unit;
}

type incoming = {
  refuse : unit -> unit;
  accept : unit -> unit -> connection;
}

type endpoint = {
  accept_next : unit -> incoming option;
  close_endpoint : unit -> unit;
  endpoint_id : string;
}

(* builder.bind() with the plan [builder_plan] describes and the
   home identity's seed as the secret key. *)
type endpoint_builder = {
  bind : builder_step list -> string -> (endpoint, string) result;
}

let with_timeout seconds f =
  let result = ref None in
  let mutex = Mutex.create () in
  let _thread =
    Thread.create
      (fun () ->
        let value = try Ok (f ()) with exn -> Error exn in
        Mutex.lock mutex;
        result := Some value;
        Mutex.unlock mutex)
      ()
  in
  let deadline = Unix.gettimeofday () +. seconds in
  let rec wait () =
    Mutex.lock mutex;
    let value = !result in
    Mutex.unlock mutex;
    match value with
    | Some value -> Some value
    | None ->
        if Unix.gettimeofday () >= deadline then None
        else begin
          Thread.delay 0.01;
          wait ()
        end
  in
  wait ()

(* flush: finish the send side and wait for the peer to acknowledge
   it, bounded by [closing_s], errors ignored. *)
let flush_stream (stream : stream) =
  ignore
    (with_timeout closing_s (fun () ->
         stream.finish ();
         stream.stopped ()))

(* One incoming connection, as iroh.ts serve: admit is asked first
   and a refused or over-budget incoming is refused before any
   stream is read; the QUIC handshake and stream open share the
   [deadline_s] budget each; the connection closes with [close_code]
   when the link ends; a hello-refused stream is flushed before
   closing. [connect] is Machines.connect for the admitted machine. *)
let serve_incoming ?persist ?budgets ?(deadline = deadline_s) registry ~admit
    ~connect (incoming : incoming) =
  if not (admit ()) then begin
    (try incoming.refuse () with _ -> ());
    None
  end
  else begin
    Mutex.lock handshakes_mutex;
    let admitted = !handshakes_in_progress < max_handshakes in
    if admitted then incr handshakes_in_progress;
    Mutex.unlock handshakes_mutex;
    if not admitted then begin
      (try incoming.refuse () with _ -> ());
      None
    end
    else
      let refused_stream = ref None in
      let result =
        try
          let connection =
            match with_timeout deadline (fun () -> incoming.accept () ()) with
            | Some (Ok connection) -> connection
            | Some (Error exn) -> raise exn
            | None -> failwith "iroh handshake deadline"
          in
          let stream =
            match with_timeout deadline connection.accept_bi with
            | Some (Ok stream) -> stream
            | Some (Error exn) ->
                connection.close close_code;
                raise exn
            | None ->
                connection.close close_code;
                failwith "iroh stream deadline"
          in
          let carrier =
            carrier ~read:stream.read ~write:stream.write_all
              ~drop:(fun () -> connection.close close_code)
              ~paths:connection.paths ()
          in
          let served =
            try
              Ok
                (Machine_link.serve ?persist ?budgets
                   ~hello_refused:(fun () -> refused_stream := Some stream)
                   registry carrier)
            with exn -> Error exn
          in
          (match served with
          | Error _ -> (
              match !refused_stream with
              | Some stream -> flush_stream stream
              | None -> ())
          | Ok _ -> ());
          connection.close close_code;
          served
        with exn -> Error exn
      in
      Mutex.lock handshakes_mutex;
      decr handshakes_in_progress;
      Mutex.unlock handshakes_mutex;
      match result with
      | Ok served ->
          connect served;
          Some served
      | Error _ -> None
  end

(* listen with a binding: configure the builder (applyN0 before
   relayMode, secret key, ALPNs), bind, record the relay mode, then
   serve every incoming on its own thread until the endpoint
   closes. Returns the endpoint; closing it ends the accept loop. *)
let listen_with ?persist ?budgets (builder : endpoint_builder) registry
    ~admit ~connect ?(offline = false) ?(relays : relays = None) ~seed () =
  match builder.bind (builder_plan ~offline relays) seed with
  | Error _ as error -> error
  | Ok endpoint ->
      Machine_link.configure_relays registry (relay_mode_of ~offline relays);
      let _accept_loop =
        Thread.create
          (fun () ->
            let rec loop () =
              match
                try endpoint.accept_next () with _ -> None
              with
              | None -> ()
              | Some incoming ->
                  ignore
                    (Thread.create
                       (fun () ->
                         ignore
                           (serve_incoming ?persist ?budgets registry ~admit
                              ~connect incoming))
                       ());
                  loop ()
            in
            loop ())
          ()
      in
      Ok endpoint

(* Binds the home's endpoint with the home key and serves every link
   that arrives on it until the scope closes. Fails when the binding
   is missing or cannot bind; links then keep coming over WebSockets
   only. *)
let listen _registry ~admit:_ ?(offline = false) ?(relays : relays = None) () =
  ignore (builder_plan ~offline relays);
  match load_binding () with
  | None -> Error no_binding_error
  | Some _ -> Error no_binding_error
