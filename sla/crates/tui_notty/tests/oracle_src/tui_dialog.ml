(* Stub Tui_dialog: scripted step/global_step/command_palette/
   render_lines with the same face Tui_notty uses (dialog
   internals are the parallel batch's crate). Leader_pending
   carries float seconds as in the real module; scripts give
   the next leader verbatim. Exhausted scripts log EXHAUSTED
   and answer Continue / Noop. *)
type key =
  | Char of string
  | Enter
  | Escape
  | Up
  | Down
  | Left
  | Right
  | Ctrl_p
  | Ctrl_n
  | Page_up
  | Page_down
  | Home
  | End
  | Backspace
  | Ctrl_c
  | Ctrl_r
  | Ctrl_d
  | Tab
  | Other

type action = Continue | Close | Select of string

type leader_state = Idle | Leader_pending of float

type global_action =
  | Open_palette
  | Run_command of string
  | Leader_armed
  | Noop

type state = { theme : Tui_theme.t; id : int }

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

let show_key = function
  | Char text -> "char:" ^ esc text
  | Enter -> "enter"
  | Escape -> "escape"
  | Up -> "up"
  | Down -> "down"
  | Left -> "left"
  | Right -> "right"
  | Ctrl_p -> "ctrl_p"
  | Ctrl_n -> "ctrl_n"
  | Page_up -> "page_up"
  | Page_down -> "page_down"
  | Home -> "home"
  | End -> "end"
  | Backspace -> "backspace"
  | Ctrl_c -> "ctrl_c"
  | Ctrl_r -> "ctrl_r"
  | Ctrl_d -> "ctrl_d"
  | Tab -> "tab"
  | Other -> "other"

let show_action = function
  | Continue -> "continue"
  | Close -> "close"
  | Select command -> "select:" ^ esc command

let show_leader = function
  | Idle -> "idle"
  | Leader_pending at ->
      Printf.sprintf "pending:%d" (int_of_float (at *. 1000.))

let show_global = function
  | Open_palette -> "open_palette"
  | Run_command command -> "run:" ^ esc command
  | Leader_armed -> "leader_armed"
  | Noop -> "noop"

let step_script : action list ref = ref []

let push_step action = step_script := !step_script @ [ action ]

let step state key =
  log
    (Printf.sprintf "dialog.step id=%d key=%s" state.id (show_key key));
  match !step_script with
  | action :: rest ->
      step_script := rest;
      (state, action)
  | [] ->
      log "dialog.step EXHAUSTED";
      (state, Continue)

let global_script : (leader_state * global_action) list ref = ref []

let push_global leader global =
  global_script := !global_script @ [ (leader, global) ]

let global_step leader key =
  log
    (Printf.sprintf "dialog.global leader=%s key=%s" (show_leader leader)
       (show_key key));
  match !global_script with
  | entry :: rest ->
      global_script := rest;
      entry
  | [] ->
      log "dialog.global EXHAUSTED";
      (leader, Noop)

let next_id = ref 100

let command_palette ~theme ~color_enabled () =
  incr next_id;
  log
    (Printf.sprintf "dialog.palette id=%d bg=%d,%d,%d color=%b" !next_id
       theme.Tui_theme.background_base.r theme.background_base.g
       theme.background_base.b color_enabled);
  { theme; id = !next_id }

let render_script : string list ref = ref []

let set_render_lines lines = render_script := lines

let render_lines ~width ~height state =
  log (Printf.sprintf "dialog.render id=%d %dx%d" state.id width height);
  !render_script

let make_state ?bg id =
  let bg =
    match bg with Some bg -> bg | None -> Tui_theme.rgb 40 50 60
  in
  { theme = Tui_theme.make bg; id }

let reset () =
  log_entries := [];
  step_script := [];
  global_script := [];
  render_script := []
