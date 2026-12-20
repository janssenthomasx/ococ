type term_event = [ Notty.Unescape.event | `Resize of int * int
                  | `Hover of int * int | `End ]
let event_s (event : term_event) =
  match event with
  | `End -> "end"
  | `Resize (w, h) -> Printf.sprintf "resize:%dx%d" w h
  | `Hover (x, y) -> Printf.sprintf "hover:%d,%d" x y
  | `Paste `Start -> "paste:start"
  | `Paste `End -> "paste:end"
  | `Mouse (kind, (x, y), mods) ->
      let kind_s = match kind with
        | `Press `Left -> "press_left" | `Press `Middle -> "press_middle"
        | `Press `Right -> "press_right" | `Drag -> "drag"
        | `Release -> "release" | `Scroll `Up -> "scroll_up"
        | `Scroll `Down -> "scroll_down" in
      Printf.sprintf "mouse:%s:%d,%d:mods=%d" kind_s x y (List.length mods)
  | `Key (key, mods) ->
      let key_s = match key with
        | `Enter -> "enter" | `Escape -> "escape" | `Tab -> "tab"
        | `Backspace -> "backspace"
        | `Arrow `Up -> "up" | `Arrow `Down -> "down"
        | `Arrow `Left -> "left" | `Arrow `Right -> "right"
        | `Uchar u -> "uchar:" ^ string_of_int (Uchar.to_int u)
        | `ASCII c -> "ascii:" ^ Twlog.esc (String.make 1 c)
        | `Function n -> "function:" ^ string_of_int n in
      Printf.sprintf "key:%s:mods=%d" key_s (List.length mods)
let parse_event (s : string) : term_event =
  let parts = String.split_on_char ':' s in
  match parts with
  | ["end"] -> `End
  | ["resize"; w; h] -> `Resize (int_of_string w, int_of_string h)
  | ["hover"; x; y] -> `Hover (int_of_string x, int_of_string y)
  | ["paste"; "start"] -> `Paste `Start
  | ["paste"; "end"] -> `Paste `End
  | ["mouse"; kind; x; y] ->
      let kind = match kind with
        | "press_left" -> `Press `Left | "press_middle" -> `Press `Middle
        | "press_right" -> `Press `Right | "drag" -> `Drag
        | "release" -> `Release | "scroll_up" -> `Scroll `Up
        | _ -> `Scroll `Down in
      `Mouse (kind, (int_of_string x, int_of_string y), [])
  | ["key"; "enter"] -> `Key (`Enter, [])
  | ["key"; "escape"] -> `Key (`Escape, [])
  | ["key"; "tab"] -> `Key (`Tab, [])
  | ["key"; "backspace"] -> `Key (`Backspace, [])
  | ["key"; "up"] -> `Key (`Arrow `Up, [])
  | ["key"; "down"] -> `Key (`Arrow `Down, [])
  | ["key"; "left"] -> `Key (`Arrow `Left, [])
  | ["key"; "right"] -> `Key (`Arrow `Right, [])
  | ["key"; "ctrl_c"] -> `Key (`ASCII 'c', [`Ctrl])
  | ["key"; "shift_tab"] -> `Key (`Tab, [`Shift])
  | ["key"; "char"; text] ->
      (* text is a single codepoint decimal *)
      `Key (`Uchar (Uchar.of_int (int_of_string text)), [])
  | ["key"; "ascii"; code] ->
      `Key (`ASCII (Char.chr (int_of_string code)), [])
  | ["key"; "function"; n] -> `Key (`Function (int_of_string n), [])
  | _ -> `End
type term = Notty_unix.Term.t
let create_term ~mouse () =
  let id = Twlog.next_id "term" in
  Twlog.logf "tui_notty.create_term mouse=%s -> %d" (Twlog.bool_s mouse) id;
  { Notty_unix.Term.id; mouse }
let release_term term =
  Twlog.logf "tui_notty.release_term term=%d" term.Notty_unix.Term.id
type reader = { id:int }
let create_input_reader term =
  let id = Twlog.next_id "reader" in
  Twlog.logf "tui_notty.create_input_reader term=%d -> %d"
    term.Notty_unix.Term.id id;
  { id }
let release_input_reader reader =
  Twlog.logf "tui_notty.release_input_reader reader=%d" reader.id
let reader_event ?timeout reader term =
  let result =
    match Twlog.pop "reader" with
    | Some "none" -> None
    | Some script -> Some (parse_event script)
    | None -> None in
  Twlog.logf "tui_notty.reader_event timeout=%s reader=%d term=%d -> %s"
    (match timeout with Some t -> Twlog.float_bits t | None -> "-")
    reader.id term.Notty_unix.Term.id
    (match result with Some e -> event_s e | None -> "none");
  result
let reader_pending reader =
  let result =
    match Twlog.pop "reader_pending" with
    | Some "1" -> true | _ -> false in
  Twlog.logf "tui_notty.reader_pending reader=%d -> %s" reader.id
    (Twlog.bool_s result);
  result
type frame_diff = { id:int }
let create_frame_diff () =
  let id = Twlog.next_id "frame_diff" in
  Twlog.logf "tui_notty.create_frame_diff -> %d" id; { id }
let invalidate_frame diff =
  Twlog.logf "tui_notty.invalidate_frame diff=%d" diff.id
let take_focus_repaint () =
  let result =
    match Twlog.pop "focus_repaint" with Some "1" -> true | _ -> false in
  Twlog.logf "tui_notty.take_focus_repaint -> %s" (Twlog.bool_s result);
  result
let diff_frame_output ?cursor_style diff ~width ~height image ~cursor =
  let result =
    Printf.sprintf "<frame diff=%d %dx%d image=%s cursor=%s style=%s>"
      diff.id width height image
      (match cursor with Some (x,y) -> Printf.sprintf "%d,%d" x y | None -> "-")
      (Twlog.int_opt_s cursor_style) in
  Twlog.logf "tui_notty.diff_frame_output -> %s" (Twlog.esc result);
  result
let write_frame frame =
  Twlog.logf "tui_notty.write_frame frame=%s" (Twlog.esc frame)
let dialog_key_of_event (event : Notty.Unescape.event) : Tui_dialog.key =
  let key = match event with
    | `Key (`Enter, _) -> Tui_dialog.Enter
    | `Key (`Escape, _) -> Tui_dialog.Escape
    | `Key (`Tab, _) -> Tui_dialog.Tab
    | `Key (`Backspace, _) -> Tui_dialog.Backspace
    | `Key (`Arrow `Up, _) -> Tui_dialog.Up
    | `Key (`Arrow `Down, _) -> Tui_dialog.Down
    | `Key (`Arrow `Left, _) -> Tui_dialog.Left
    | `Key (`Arrow `Right, _) -> Tui_dialog.Right
    | `Key (`ASCII 'c', [`Ctrl]) -> Tui_dialog.Ctrl_c
    | `Key (`Uchar u, _) ->
        let cp = Uchar.to_int u in
        if cp < 128 then Tui_dialog.Char (String.make 1 (Char.chr cp))
        else Tui_dialog.Char (Printf.sprintf "<u%d>" cp)
    | `Key (`ASCII c, _) -> Tui_dialog.Char (String.make 1 c)
    | _ -> Tui_dialog.Other_key "other" in
  Twlog.logf "tui_notty.dialog_key_of_event event=%s -> %s"
    (event_s (event :> term_event)) (Tui_dialog.key_s key);
  key
let is_return (event : Notty.Unescape.event) =
  let result = match event with `Key (`Enter, _) -> true | _ -> false in
  Twlog.logf "tui_notty.is_return event=%s -> %s"
    (event_s (event :> term_event)) (Twlog.bool_s result);
  result
let is_newline (event : Notty.Unescape.event) =
  let result = match event with
    | `Key (`ASCII '\n', _) -> true | _ -> false in
  Twlog.logf "tui_notty.is_newline event=%s -> %s"
    (event_s (event :> term_event)) (Twlog.bool_s result);
  result
let text_of_event (event : Notty.Unescape.event) =
  let result = match event with
    | `Key (`Uchar u, _) ->
        let cp = Uchar.to_int u in
        if cp < 128 then Some (String.make 1 (Char.chr cp))
        else Some (Printf.sprintf "<u%d>" cp)
    | `Key (`ASCII c, []) -> Some (String.make 1 c)
    | _ -> None in
  Twlog.logf "tui_notty.text_of_event event=%s -> %s"
    (event_s (event :> term_event)) (Twlog.opt_s result);
  result
