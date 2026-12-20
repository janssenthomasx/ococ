(* Tui_dialog face stub: lib/tui_dialog.ml (1984 lines) is
   not ported as a crate yet, so the oracle drives
   lib/tui_notty.ml against this scripted face and the SLA
   port mirrors it exactly (tn_dialog_* in tui_notty.sla).
   key/action/leader_state/global_action shapes and
   leader_commands/global_step logic are verbatim from
   lib/tui_dialog.ml lines 1063-1084 and 1180-1225 (the
   Leader_pending deadline is Unix.gettimeofday () +. 2.0,
   as in the original; only its kind is observed). state
   keeps the fields tui_notty reaches (theme, color_enabled
   via command_palette) plus the stub's deterministic
   step/render state (name/filter/selected over the fixed
   options alpha/beta/gamma); step semantics follow the
   original's shape (escape/ctrl+c close, ctrl+c clears a
   non-empty filter, movement wraps over the options,
   enter selects, backspace/char edit the filter).
   render_lines is deterministic: styled title, filter line,
   option rows, padded to the clamped size. *)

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

type state = {
  name : string;
  filter : string;
  selected : int;
  theme : Tui_theme.t;
  color_enabled : bool;
}

let options = [ "alpha"; "beta"; "gamma" ]

let command_palette ?(theme = Tui_theme.default)
    ?(color_enabled = true) () =
  { name = "palette"; filter = ""; selected = 0; theme; color_enabled }

(* Stub-only constructor for the oracle scenarios. *)
let make ?(theme = Tui_theme.default) ?(color_enabled = true)
    ~name ~filter ~selected () =
  { name; filter; selected; theme; color_enabled }

let drop_last_char s =
  match List.rev (Tui_util.graphemes s) with
  | [] -> s
  | last :: _ -> String.sub s 0 (String.length s - String.length last)

let step state key =
  match key with
  | Escape -> (state, Close)
  | Ctrl_c when state.filter <> "" ->
      ({ state with filter = ""; selected = 0 }, Continue)
  | Ctrl_c -> (state, Close)
  | Up | Ctrl_p ->
      let selected = state.selected - 1 in
      ({ state with selected = (if selected < 0 then 2 else selected) },
       Continue)
  | Down | Ctrl_n ->
      let selected = state.selected + 1 in
      ({ state with selected = (if selected > 2 then 0 else selected) },
       Continue)
  | Page_up ->
      let selected = state.selected - 10 in
      ({ state with selected = (if selected < 0 then 2 else selected) },
       Continue)
  | Page_down ->
      let selected = state.selected + 10 in
      ({ state with selected = (if selected > 2 then 0 else selected) },
       Continue)
  | Home -> ({ state with selected = 0 }, Continue)
  | End -> ({ state with selected = 2 }, Continue)
  | Enter ->
      let selected = max 0 (min 2 state.selected) in
      (state, Select (List.nth options selected))
  | Backspace ->
      ({ state with filter = drop_last_char state.filter; selected = 0 },
       Continue)
  | Char text ->
      ({ state with filter = state.filter ^ text; selected = 0 },
       Continue)
  | Left | Right | Ctrl_r | Ctrl_d | Tab | Other -> (state, Continue)

let leader_commands =
  [
    ("q", "app.exit");
    ("n", "session.new");
    ("l", "session.list");
    ("m", "model.list");
    ("a", "agent.list");
    ("b", "session.sidebar.toggle");
    ("s", "opencode.status");
    ("x", "session.export");
    ("g", "session.timeline");
    ("c", "session.compact");
    ("u", "session.undo");
    ("r", "session.redo");
    ("e", "prompt.editor");
    ("t", "terminal.toggle");
    ("f", "session.find");
    ("y", "messages.copy");
  ]

let global_step leader key =
  match (leader, key) with
  | Idle, Ctrl_p -> (Idle, Open_palette)
  | Idle, Char "\024" ->
      (Leader_pending (Unix.gettimeofday () +. 2.0), Leader_armed)
  | Leader_pending _, Char text -> (
      match List.assoc_opt text leader_commands with
      | Some command -> (Idle, Run_command command)
      | None -> (Idle, Noop))
  | Leader_pending _, _ -> (Idle, Noop)
  | Idle, _ -> (Idle, Noop)

let render_lines ~width ~height state =
  let width, height = Tui_util.clamp_terminal_size width height in
  let title =
    Tui_theme.style ~enabled:state.color_enabled
      ~fg:(Tui_theme.rgb 255 255 255)
      ~bg:state.theme.background_base ~bold:true
      ("dialog:" ^ state.name)
  in
  let lines =
    [
      Tui.pad width title;
      Tui.pad width
        (Printf.sprintf "filter=%s selected=%d" state.filter
           state.selected);
    ]
    @ List.mapi
        (fun i option ->
          Tui.pad width
            ((if i = state.selected then "> " else "  ") ^ option))
        options
  in
  let rec pad_to lines =
    if List.length lines >= height then lines
    else pad_to (lines @ [ Tui.pad width "" ])
  in
  pad_to lines |> List.filteri (fun i _ -> i < height)
