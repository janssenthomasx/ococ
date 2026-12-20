(* Deterministic host seams for the tui_live oracle: clock, id
   generators, terminal size/events, stdin lines, the scripted
   Tui_notty.step_app key face and the draw log. The SLA port
   models the same faces with injected structs (TODO(G320),
   TODO(G323), TODO(G325)); both sides must observe identical
   values for the differential to hold. *)

exception Exhausted

let now_ms_ref = ref 1000L
let now_f_ref = ref 100.0
let msg_counter = ref 0
let ses_counter = ref 0
let placeholder_index = ref 0
let isatty_flag = ref false
let cwd_ref = ref "/work"
let term_w = ref 80
let term_h = ref 24

let now_ms () = !now_ms_ref
let gettimeofday () = !now_f_ref

let gen_msg_id () =
  incr msg_counter;
  "msg_gen" ^ string_of_int !msg_counter

let gen_ses_id () =
  incr ses_counter;
  "ses_gen" ^ string_of_int !ses_counter

let isatty () = !isatty_flag
let getcwd () = !cwd_ref

(* stdin lines for the non-tty run loop *)
let input_lines : string list ref = ref []

let input_line () =
  match !input_lines with
  | [] -> raise End_of_file
  | line :: rest ->
      input_lines := rest;
      line

(* Terminal event shapes mirror Notty.Unescape.event plus the
   Tui_notty additions; Tui_notty.term_event aliases this type. *)
type direction = [ `Left | `Right | `Up | `Down ]

type key =
  [ `ASCII of char
  | `Uchar of Uchar.t
  | `Escape
  | `Backspace
  | `Tab
  | `Enter
  | `Arrow of direction
  | `Page of [ `Up | `Down ]
  | `Home
  | `End
  | `Insert
  | `Delete
  | `Function of int ]

type mods = [ `Shift | `Ctrl | `Meta ] list

type term_event =
  [ `Key of (key * mods)
  | `Mouse of ([ `Press of int | `Release | `Drag ] * (int * int) * mods)
  | `Paste of [ `Start | `End ]
  | `Resize of (int * int)
  | `End
  | `Hover of (int * int) ]

let term_events : term_event list ref = ref []

let next_term_event () =
  match !term_events with
  | [] -> raise Exhausted
  | event :: rest ->
      term_events := rest;
      event

let pendings : bool list ref = ref []

let next_pending () =
  match !pendings with
  | [] -> false
  | pending :: rest ->
      pendings := rest;
      pending

(* Scripted step_app Key face: one entry per Key event. *)
type app_entry = {
  action_kind : int; (* 0 Continue, 1 Exit, 2 Submit, 3 Command *)
  text : string;
  set_input : bool;
  input : string;
  set_mode : int; (* -1 keep, 0 Normal, 1 Shell *)
  dialog_kind : int; (* 0 keep, 1 clear, 2 set *)
  dialog_id : string;
  dialog_lines : string list;
  leader : int; (* -1 keep, 0 Idle, n>0 Leader_pending n *)
}

let app_script : app_entry list ref = ref []

let next_app_entry () =
  match !app_script with
  | [] -> None
  | entry :: rest ->
      app_script := rest;
      Some entry

(* Draw log filled by the Tui_notty stub frame writer. *)
let draws = ref 0
let last_lines : string list ref = ref []
let last_cursor : (int * int) option ref = ref None

let reset_draws () =
  draws := 0;
  last_lines := [];
  last_cursor := None
