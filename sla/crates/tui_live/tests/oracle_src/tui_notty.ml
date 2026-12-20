(* Stub for lib/tui_notty.ml: verbatim app/step_app non-Key
   branches, key predicates and cursor; Key handling is the
   scripted host face (Seam.app_script), frames are recorded
   into the Seam draw log instead of written to a terminal. *)

type key = Seam.key
type mods = Seam.mods
type term_event = Seam.term_event

type app = {
  tui : Tui.state;
  dialog : Tui_dialog.state option;
  leader : Tui_dialog.leader_state;
  width : int;
  height : int;
  pasting : bool;
  mouse : (int * int) option;
}

type app_action =
  | Continue
  | Exit
  | Submit of string
  | Command of string

let create_app ?(width = 80) ?(height = 24) tui =
  let width, height = Tui_util.clamp_terminal_size width height in
  {
    tui;
    dialog = None;
    leader = Tui_dialog.Idle;
    width;
    height;
    pasting = false;
    mouse = None;
  }

let has_mod mods m = List.mem m mods

let utf8_of_uchar u =
  let buf = Buffer.create 4 in
  Buffer.add_utf_8_uchar buf u;
  Buffer.contents buf

let is_return = function
  | `Key (`ASCII ('M' | 'm'), mods) -> mods = [ `Ctrl ]
  | _ -> false

let is_ctrl letter = function
  | `Key (`ASCII c, mods) ->
      has_mod mods `Ctrl && Char.lowercase_ascii c = letter
  | _ -> false

let text_of_event = function
  | `Key (`ASCII c, mods)
    when (not (has_mod mods `Ctrl)) && not (has_mod mods `Meta) ->
      Some (String.make 1 c)
  | `Key (`Uchar u, mods)
    when (not (has_mod mods `Ctrl)) && not (has_mod mods `Meta) ->
      Some (utf8_of_uchar u)
  | _ -> None

let step_app app (event : term_event) =
  match event with
  | `Resize (width, height) ->
      ({ app with width = max 1 width; height = max 1 height }, Continue)
  | `End -> (app, Exit)
  | `Mouse (_, pos, _) -> ({ app with mouse = Some pos }, Continue)
  | `Hover pos -> ({ app with mouse = Some pos }, Continue)
  | `Paste `Start -> ({ app with pasting = true }, Continue)
  | `Paste `End -> ({ app with pasting = false }, Continue)
  | `Key _ -> (
      match Seam.next_app_entry () with
      | None -> (app, Continue)
      | Some entry ->
          let tui = app.tui in
          let tui =
            if entry.set_input then { tui with Tui.input = entry.input }
            else tui
          in
          let tui =
            if entry.set_mode >= 0 then
              {
                tui with
                Tui.mode =
                  (if entry.set_mode = 1 then Tui.Shell else Tui.Normal);
              }
            else tui
          in
          let dialog =
            if entry.dialog_kind = 1 then None
            else if entry.dialog_kind = 2 then
              Some
                { Tui_dialog.id = entry.dialog_id; lines = entry.dialog_lines }
            else app.dialog
          in
          let leader =
            if entry.leader >= 0 then
              if entry.leader = 0 then Tui_dialog.Idle
              else Tui_dialog.Leader_pending (float_of_int entry.leader)
            else app.leader
          in
          let app = { app with tui; dialog; leader } in
          let action =
            match entry.action_kind with
            | 1 -> Exit
            | 2 -> Submit entry.text
            | 3 -> Command entry.text
            | _ -> Continue
          in
          (app, action))

let cursor_of_app app =
  match app.dialog with
  | Some _ -> None
  | None ->
      let padding = if app.width < 44 then 1 else 2 in
      let x =
        padding + 1
        + (if app.tui.input = "" then 0 else Tui.text_width app.tui.input)
      in
      Some (min x (max 0 (app.width - 1)), max 0 (app.height - 5))

type image = {
  bg : Tui_theme.color;
  width : int;
  height : int;
  lines : string list;
}

let notty_color (c : Tui_theme.color) = c

let image_of_lines ?default_bg ?width ?height lines =
  {
    bg = Option.value default_bg ~default:Tui_theme.transparent;
    width = Option.value width ~default:0;
    height = Option.value height ~default:(List.length lines);
    lines;
  }

type frame_diff = unit

let create_frame_diff () = ()

let diff_frame_output ?cursor_style _diff ~width ~height image ~cursor =
  ignore cursor_style;
  ignore width;
  ignore height;
  Seam.draws := !Seam.draws + 1;
  Seam.last_lines := image.lines;
  Seam.last_cursor := cursor;
  ""

let write_frame _text = ()

let create_term ?(mouse = true) () =
  ignore mouse;
  ()

let release_term _term = ()
