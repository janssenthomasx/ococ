(* Stub Notty_unix: scripted Term host. Term.create/release/
   refresh/image/cursor/event and Winch.add record into a log;
   size and event queues are scripted by the harness;
   fire_winch simulates SIGWINCH delivery (updates term size,
   then invokes registered callbacks). *)

let log_entries : string list ref = ref []

let log line = log_entries := !log_entries @ [ line ]

let take_log () =
  let entries = !log_entries in
  log_entries := [];
  entries

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 0x20 && code < 0x7F then Buffer.add_char buf c
      else Printf.bprintf buf "\\x%02x" code)
    s;
  Buffer.contents buf

type term_event_script = Event of Notty.Unescape.event | Raise of string

module Term = struct
  type t = { id : int; mutable size : int * int }

  let next_id = ref 0
  let scripted_size = ref (80, 24)
  let event_queue : term_event_script list ref = ref []
  let live_terms : t list ref = ref []

  let set_size size = scripted_size := size

  let push_event event = event_queue := !event_queue @ [ Event event ]

  let push_raise msg = event_queue := !event_queue @ [ Raise msg ]

  let create ~mouse ~bpaste () =
    incr next_id;
    let term = { id = !next_id; size = !scripted_size } in
    live_terms := term :: !live_terms;
    log
      (Printf.sprintf "term.create id=%d mouse=%b bpaste=%b" term.id mouse
         bpaste);
    term

  let release term =
    log (Printf.sprintf "term.release id=%d" term.id);
    live_terms := List.filter (fun t -> t.id <> term.id) !live_terms

  let refresh term = log (Printf.sprintf "term.refresh id=%d" term.id)

  let size term = term.size

  let pending _term = !event_queue <> []

  let image term img =
    let buf = Buffer.create 256 in
    Notty.Render.to_buffer buf Notty.Cap.ansi (0, 0)
      (Notty.I.width img, Notty.I.height img)
      img;
    log
      (Printf.sprintf "term.image id=%d %dx%d %s" term.id
         (Notty.I.width img) (Notty.I.height img)
         (esc (Buffer.contents buf)))

  let cursor term pos =
    log
      (match pos with
       | None -> Printf.sprintf "term.cursor id=%d none" term.id
       | Some (x, y) -> Printf.sprintf "term.cursor id=%d %d,%d" term.id x y)

  let event term =
    match !event_queue with
    | Event ev :: rest ->
        event_queue := rest;
        log (Printf.sprintf "term.event id=%d" term.id);
        ev
    | Raise msg :: rest ->
        event_queue := rest;
        log (Printf.sprintf "term.event id=%d raise" term.id);
        failwith msg
    | [] ->
        log (Printf.sprintf "term.event id=%d exhausted" term.id);
        failwith "script exhausted: term_event"

  module Winch = struct
    let callbacks : (int * ((int * int) -> unit)) list ref = ref []
    let next_cb = ref 0
    let raise_on_add = ref false

    let set_raise_on_add value = raise_on_add := value

    let add _fd callback =
      if !raise_on_add then failwith "winch add failed";
      incr next_cb;
      let id = !next_cb in
      callbacks := (id, callback) :: !callbacks;
      log (Printf.sprintf "winch.add id=%d" id);
      `Revert
        (fun () ->
          callbacks := List.filter (fun (cb_id, _) -> cb_id <> id) !callbacks;
          log (Printf.sprintf "winch.revert id=%d" id))

    let fire size =
      List.iter (fun term -> term.size <- size) !live_terms;
      List.iter (fun (_, callback) -> callback size) !callbacks
  end
end

let winsize_script : (int * int) option ref = ref None

let set_winsize size = winsize_script := size

let winsize _fd = !winsize_script

let reset () =
  log_entries := [];
  Term.event_queue := [];
  Term.live_terms := [];
  Term.Winch.callbacks := [];
  Term.Winch.raise_on_add := false;
  winsize_script := None
