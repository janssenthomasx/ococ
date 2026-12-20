(* Notty_unix face stub: lib/tui_notty.ml reaches
   Term.create/release/refresh/size/image/cursor/event,
   Term.Winch.add and winsize. The real notty_unix drives a
   tty; here the host scripts size/events/winsize and every
   call is logged, mirroring the SLA TnHost term face
   (tn_term_ face). Stub-only setters/log accessors are prefixed
   [stub_]. Term.event raises Failure when the script is
   exhausted or at the scripted failure index, modeling an
   exception escaping Term.event. *)

let log_rev : string list ref = ref []
let stub_log () = List.rev !log_rev
let stub_clear_log () = log_rev := []
let note entry = log_rev := entry :: !log_rev

let size_ref = ref (80, 24)
let stub_set_size size = size_ref := size
let winsize_ref : (int * int) option ref = ref None
let stub_set_winsize value = winsize_ref := value
let events_ref : Notty.Unescape.event list ref = ref []
let event_pos = ref 0
let event_fail_at = ref (-1)

let stub_set_events events =
  events_ref := events;
  event_pos := 0

let stub_set_event_fail_at index = event_fail_at := index
let winch_fail = ref false
let stub_set_winch_fail value = winch_fail := value
let winch_callback : ((int * int) -> unit) option ref = ref None

let stub_fire_winch size =
  match !winch_callback with Some callback -> callback size | None -> ()

let winsize _fd = !winsize_ref

module Term = struct
  type t = { id : int }

  let next_id = ref 1

  let create ~mouse ~bpaste () =
    let id = !next_id in
    incr next_id;
    note
      (Printf.sprintf "create mouse=%b bpaste=%b" mouse bpaste);
    { id }

  let release term = note (Printf.sprintf "release %d" term.id)
  let refresh term = note (Printf.sprintf "refresh %d" term.id)
  let size _term = !size_ref

  let image _term image =
    note
      (Printf.sprintf "image %dx%d" (Notty.I.width image)
         (Notty.I.height image))

  let cursor _term cursor =
    match cursor with
    | Some (x, y) -> note (Printf.sprintf "cursor %d,%d" x y)
    | None -> note "cursor none"

  let event _term =
    if !event_fail_at >= 0 && !event_pos >= !event_fail_at then
      failwith "term event"
    else
      match List.nth_opt !events_ref !event_pos with
      | Some event ->
          incr event_pos;
          event
      | None -> failwith "term event"

  module Winch = struct
    let add _fd callback =
      if !winch_fail then failwith "winch"
      else begin
        winch_callback := Some callback;
        note "winch add";
        `Revert
          (fun () ->
            winch_callback := None;
            note "winch revert")
      end
  end
end
