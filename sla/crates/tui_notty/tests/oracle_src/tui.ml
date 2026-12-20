(* Stub Tui: scripted state/step/render_lines/create with the
   same face Tui_notty uses. step pops a scripted
   (new_input, action); exhausted scripts log EXHAUSTED and
   answer Continue. render_lines returns harness-set lines.
   text_width is the real Tui_util.string_width. *)
type key =
  | Char of string
  | Enter
  | Backspace
  | Ctrl_c
  | Ctrl_d
  | Ctrl_l
  | Escape
  | Other

type action = Continue | Exit | Submit of string

type state = {
  theme : Tui_theme.t;
  color_enabled : bool;
  input : string;
  id : int;
}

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
  | Backspace -> "backspace"
  | Ctrl_c -> "ctrl_c"
  | Ctrl_d -> "ctrl_d"
  | Ctrl_l -> "ctrl_l"
  | Escape -> "escape"
  | Other -> "other"

let show_action = function
  | Continue -> "continue"
  | Exit -> "exit"
  | Submit text -> "submit:" ^ esc text

let step_script : (string * action) list ref = ref []

let push_step input action = step_script := !step_script @ [ (input, action) ]

let step state key =
  log
    (Printf.sprintf "tui.step id=%d key=%s input=%s" state.id (show_key key)
       (esc state.input));
  match !step_script with
  | (input, action) :: rest ->
      step_script := rest;
      ({ state with input }, action)
  | [] ->
      log "tui.step EXHAUSTED";
      (state, Continue)

let render_script : string list ref = ref []

let set_render_lines lines = render_script := lines

let render_lines ~width ~height state =
  log (Printf.sprintf "tui.render id=%d %dx%d" state.id width height);
  !render_script

let default_bg = ref (Tui_theme.rgb 10 20 30)

let set_default_bg color = default_bg := color

let next_id = ref 0

let show_opt = function None -> "-" | Some value -> esc value

let create ?(agent = "build") ?(model = "") ?(provider = "") ?variant
    ~directory ?theme ?(color_enabled = true) session =
  incr next_id;
  let theme =
    match theme with
    | Some theme -> theme
    | None -> Tui_theme.make !default_bg
  in
  log
    (Printf.sprintf
       "tui.create id=%d agent=%s model=%s provider=%s variant=%s dir=%s \
        bg=%d,%d,%d color=%b session=%d"
       !next_id (esc agent) (esc model) (esc provider) (show_opt variant)
       (esc directory) theme.Tui_theme.background_base.r
       theme.background_base.g theme.background_base.b color_enabled
       session.Session.id);
  { theme; color_enabled; input = ""; id = !next_id }

let make_state ?(input = "") ?(color_enabled = true) ?bg id =
  let bg = match bg with Some bg -> bg | None -> !default_bg in
  { theme = Tui_theme.make bg; color_enabled; input; id }

let text_width = Tui_util.string_width

let reset () =
  log_entries := [];
  step_script := [];
  render_script := []
