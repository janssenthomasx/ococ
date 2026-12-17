(* notty adapter for the opencode TUI. Interface semantics are 1:1
   opencode (docs/TUI.md); notty is only the rendering/input engine
   (docs/NOTTY-SPIKE.md). Layout, keybindings and theme stay in
   lib/tui.ml, lib/tui_dialog.ml and lib/tui_theme.ml: this module
   turns their render lines into notty images and notty events into
   their key types, and owns the Term run loop (alternate screen,
   resize, mouse, bracketed paste). *)

(* --- render lines -> notty image --- *)

(* Tui_theme.style emits only reset/bold/dim and truecolor fg/bg SGR
   sequences; parse exactly those back into notty attributes so the
   theme colors survive the trip through render lines. Dim has no
   notty style and is dropped. Unknown sequences are dropped too. *)
let attr_of_sgr params =
  let rec go attr = function
    | [] -> attr
    | 0 :: rest -> go Notty.A.empty rest
    | 1 :: rest -> go Notty.A.(attr ++ st bold) rest
    | 2 :: rest -> go attr rest (* dim: no notty equivalent *)
    | 38 :: 2 :: r :: g :: b :: rest ->
        go Notty.A.(attr ++ fg (rgb_888 ~r ~g ~b)) rest
    | 48 :: 2 :: r :: g :: b :: rest ->
        go Notty.A.(attr ++ bg (rgb_888 ~r ~g ~b)) rest
    | _ :: rest -> go attr rest
  in
  go Notty.A.empty params

let image_of_line line =
  let len = String.length line in
  let segments = ref [] in
  let attr = ref Notty.A.empty in
  let start = ref 0 in
  let flush upto =
    if upto > !start then
      segments :=
        Notty.I.string !attr (String.sub line !start (upto - !start))
        :: !segments
  in
  let rec scan i =
    if i < len then
      if line.[i] = '\027' && i + 1 < len && line.[i + 1] = '[' then begin
        let rec find_m j =
          if j >= len then None
          else if line.[j] = 'm' then Some j
          else find_m (j + 1)
        in
        match find_m (i + 2) with
        | Some j ->
            flush i;
            let params =
              String.sub line (i + 2) (j - i - 2)
              |> String.split_on_char ';'
              |> List.map (fun p ->
                     if p = "" then 0 else int_of_string_opt p |> Option.value ~default:(-1))
            in
            attr := attr_of_sgr params;
            start := j + 1;
            scan (j + 1)
        | None -> scan (i + 1)
      end
      else scan (i + 1)
  in
  scan 0;
  flush len;
  match List.rev !segments with
  | [] -> Notty.I.empty
  | images -> Notty.I.hcat images


(* --- hyperlinks (ui/link.tsx) ---
   opentui marks every cell of an <a href> with its URL and emits
   OSC 8; notty cells carry no hyperlink, so the app layer
   resolves clicks from the rendered text (urlRanges) and the
   OSC 8 sequence is available for line-based output. *)

(* urlRanges: scheme URLs up to whitespace or angle/quote
   delimiters, sentence punctuation and closing brackets trimmed
   from the end; unparseable dropped. Byte ranges returned. *)
let url_ranges text =
  let n = String.length text in
  let starts_with i prefix =
    let m = String.length prefix in
    i + m <= n && String.sub text i m = prefix
  in
  let is_url_char c =
    not
      (c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '<'
       || c = '>' || c = '"' || c = '\'' || c = '`')
  in
  let is_trim c =
    c = ')' || c = ',' || c = '.' || c = ';' || c = ':' || c = '!'
    || c = '?' || c = ']'
  in
  let rec scan i acc =
    if i >= n then List.rev acc
    else if starts_with i "http://" || starts_with i "https://" then
      let rec extend j =
        if j < n && is_url_char text.[j] then extend (j + 1) else j
      in
      let raw_end = extend i in
      let rec trim j =
        if j > i && is_trim text.[j - 1] then trim (j - 1) else j
      in
      let stop = trim raw_end in
      let href = String.sub text i (stop - i) in
      (* URL.canParse: a host must follow the scheme *)
      let host_start =
        if starts_with i "https://" then i + 8 else i + 7
      in
      if stop > host_start then
        scan raw_end ((i, stop, href) :: acc)
      else scan raw_end acc
    else scan (i + 1) acc
  in
  scan 0 []

(* OSC 8 hyperlink sequence around display text *)
let osc8 ~href text =
  "\027]8;;" ^ href ^ "\027\\" ^ text ^ "\027]8;;\027\\"

(* clickedLink over plain rendered lines: the URL whose range
   covers cell (x, y), if any. A wrapped link resolves on any
   row it occupies because each row's text carries its segment
   only when the URL itself is printed there. *)
let link_at_lines lines ~x ~y =
  match List.nth_opt lines y with
  | None -> None
  | Some line ->
      url_ranges line
      |> List.find_map (fun (start, stop, href) ->
             let col_start =
               Tui.text_width (String.sub line 0 start)
             in
             let col_stop =
               col_start
               + Tui.text_width (String.sub line start (stop - start))
             in
             if x >= col_start && x < col_stop then Some href
             else None)

let image_of_lines lines = Notty.I.vcat (List.map image_of_line lines)

(* Dialog backdrop: rgba(0,0,0,150) over the base (ui/dialog.tsx).
   notty cells have no alpha, so scale every truecolor fg/bg in
   the ANSI base lines by (255-150)/255 before parsing them back.
   Segments without an explicit color keep the terminal default,
   where the original darkens the default background too. *)
let dim_channel c = c * (255 - 150) / 255

let dim_line line =
  let len = String.length line in
  let buf = Buffer.create (len + 16) in
  let rec scan i =
    if i < len then
      if line.[i] = '\027' && i + 1 < len && line.[i + 1] = '[' then begin
        let rec find_m j =
          if j >= len then None
          else if line.[j] = 'm' then Some j
          else find_m (j + 1)
        in
        match find_m (i + 2) with
        | Some j ->
            let params =
              String.sub line (i + 2) (j - i - 2)
              |> String.split_on_char ';'
              |> List.map (fun p ->
                     if p = "" then 0
                     else int_of_string_opt p |> Option.value ~default:(-1))
            in
            let rec dim = function
              | (38 | 48) as kind :: 2 :: r :: g :: b :: rest ->
                  kind :: 2 :: dim_channel r :: dim_channel g
                  :: dim_channel b :: dim rest
              | p :: rest -> p :: dim rest
              | [] -> []
            in
            Buffer.add_string buf "\027[";
            Buffer.add_string buf
              (String.concat ";" (List.map string_of_int (dim params)));
            Buffer.add_char buf 'm';
            scan (j + 1)
        | None ->
            Buffer.add_char buf line.[i];
            scan (i + 1)
      end
      else begin
        Buffer.add_char buf line.[i];
        scan (i + 1)
      end
  in
  scan 0;
  Buffer.contents buf

let dim_lines lines = List.map dim_line lines

let dim_image_of_lines lines = image_of_lines (dim_lines lines)

let image_of_state ~width ~height state =
  image_of_lines (Tui.render_lines ~width ~height state)

let image_of_dialog ~width ~height dialog =
  image_of_lines (Tui_dialog.render_lines ~width ~height dialog)

(* Render an image to a string; used by tests to diff against the
   pure render lines exactly as the spike did. *)
let render_to_string ?(cap = Notty.Cap.dumb) ~width ~height image =
  let buf = Buffer.create 4096 in
  Notty.Render.to_buffer buf cap (0, 0) (width, height) image;
  Buffer.contents buf

(* --- notty events -> Tui / Tui_dialog keys --- *)

let has_mod mods m = List.mem m mods

let utf8_of_uchar u =
  let buf = Buffer.create 4 in
  Buffer.add_utf_8_uchar buf u;
  Buffer.contents buf

(* CR/LF normalization (docs/NOTTY-SPIKE.md): notty reports the
   return key (CR) as ASCII 'M' + ctrl and ctrl+j (LF) as `Enter.
   Original opencode: return submits (input.submit), ctrl+j inserts
   a newline (input.newline), so CR maps to Tui.Enter and LF to a
   literal newline character appended to the input.

   This only works if the tty does not translate CR to NL first:
   notty's Term.create clears icanon/echo but leaves ICRNL on, so
   on a default terminal the return key arrived as LF (`Enter) and
   was inserted as a newline instead of submitting. create_term
   clears icrnl/inlcr/igncr before Term.create (as lib/tui.ml and
   lib/mini.ml already do for their raw modes) and release_term
   restores the original settings after Term.release. *)
let saved_tc : Unix.terminal_io option ref = ref None

let disable_cr_translation () =
  try
    let tc = Unix.tcgetattr Unix.stdin in
    if !saved_tc = None then saved_tc := Some tc;
    Unix.tcsetattr Unix.stdin Unix.TCSANOW
      { tc with c_icrnl = false; c_inlcr = false; c_igncr = false }
  with Unix.Unix_error _ -> ()

let create_term () =
  disable_cr_translation ();
  Notty_unix.Term.create ~mouse:true ~bpaste:true ()

let release_term term =
  Notty_unix.Term.release term;
  match !saved_tc with
  | Some tc ->
      saved_tc := None;
      (try Unix.tcsetattr Unix.stdin Unix.TCSANOW tc
       with Unix.Unix_error _ -> ())
  | None -> ()

(* After an external editor suspend (release_term), re-apply the
   CR setting before refreshing, or Enter breaks again. *)
let resume_term term =
  disable_cr_translation ();
  Notty_unix.Term.refresh term

let is_return = function
  | `Key (`ASCII ('M' | 'm'), mods) -> has_mod mods `Ctrl
  | _ -> false

let is_newline = function `Key (`Enter, _) -> true | _ -> false

let is_ctrl letter = function
  | `Key (`ASCII c, mods) ->
      has_mod mods `Ctrl && Char.lowercase_ascii c = letter
  | _ -> false

let is_shift_tab = function
  | `Key (`Tab, mods) -> has_mod mods `Shift
  | _ -> false

(* Plain text of a key event, if it is text input: ASCII/Uchar with
   no ctrl/meta (shift alone is fine, the character already carries
   its case). *)
let text_of_event = function
  | `Key (`ASCII c, mods)
    when (not (has_mod mods `Ctrl)) && not (has_mod mods `Meta) ->
      Some (String.make 1 c)
  | `Key (`Uchar u, mods)
    when (not (has_mod mods `Ctrl)) && not (has_mod mods `Meta) ->
      Some (utf8_of_uchar u)
  | _ -> None

let tui_key_of_event (event : Notty.Unescape.event) : Tui.key option =
  match event with
  | `Mouse _ | `Paste _ -> None
  | `Key _ ->
      if is_return event then Some Tui.Enter
      else if is_newline event then Some (Tui.Char "\n")
      else if is_ctrl 'c' event then Some Tui.Ctrl_c
      else if is_ctrl 'd' event then Some Tui.Ctrl_d
      else if is_ctrl 'l' event then Some Tui.Ctrl_l
      else
        match event with
        | `Key (`Escape, _) -> Some Tui.Escape
        | `Key (`Backspace, _) -> Some Tui.Backspace
        | _ -> (
            match text_of_event event with
            | Some text -> Some (Tui.Char text)
            | None -> Some Tui.Other)

(* Dialog keys (config/keybind.ts dialog.select bindings): ctrl+p prev,
   ctrl+n next, arrows, pageup/pagedown, home/end, return submit,
   esc/ctrl+c close, typing filters. LF is not submit here. *)
let dialog_key_of_event (event : Notty.Unescape.event) : Tui_dialog.key =
  if is_return event then Tui_dialog.Enter
  else if is_ctrl 'p' event then Tui_dialog.Ctrl_p
  else if is_ctrl 'n' event then Tui_dialog.Ctrl_n
  else if is_ctrl 'c' event then Tui_dialog.Ctrl_c
  else if is_ctrl 'r' event then Tui_dialog.Ctrl_r
  else if is_ctrl 'd' event then Tui_dialog.Ctrl_d
  else
    match event with
    | `Key (`Tab, _) -> Tui_dialog.Tab
    | `Key (`Escape, _) -> Tui_dialog.Escape
    | `Key (`Arrow `Up, _) -> Tui_dialog.Up
    | `Key (`Arrow `Down, _) -> Tui_dialog.Down
    | `Key (`Arrow `Left, _) -> Tui_dialog.Left
    | `Key (`Arrow `Right, _) -> Tui_dialog.Right
    | `Key (`Page `Up, _) -> Tui_dialog.Page_up
    | `Key (`Page `Down, _) -> Tui_dialog.Page_down
    | `Key (`Home, _) -> Tui_dialog.Home
    | `Key (`End, _) -> Tui_dialog.End
    | `Key (`Backspace, _) -> Tui_dialog.Backspace
    | _ -> (
        match text_of_event event with
        | Some text -> Tui_dialog.Char text
        | None -> Tui_dialog.Other)

(* Key as Tui_dialog.global_step expects it outside a dialog:
   ctrl+p opens the palette, ctrl+x is the leader Char "\024",
   the following character selects the leader command. *)
let global_key_of_event (event : Notty.Unescape.event) : Tui_dialog.key =
  if is_ctrl 'p' event then Tui_dialog.Ctrl_p
  else if is_ctrl 'x' event then Tui_dialog.Char "\024"
  else dialog_key_of_event event

(* --- application state: TUI + optional dialog + leader --- *)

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

type term_event = [ Notty.Unescape.event | `Resize of (int * int) | `End ]

let create_app ?(width = 80) ?(height = 24) tui =
  {
    tui;
    dialog = None;
    leader = Tui_dialog.Idle;
    width;
    height;
    pasting = false;
    mouse = None;
  }

let image_of_app app =
  match app.dialog with
  | Some dialog -> image_of_dialog ~width:app.width ~height:app.height dialog
  | None -> image_of_state ~width:app.width ~height:app.height app.tui

let command_action = function
  | "app.exit" -> Exit
  | command -> Command command

let step_app app (event : term_event) =
  match event with
  | `Resize (width, height) ->
      ({ app with width = max 1 width; height = max 1 height }, Continue)
  | `End -> (app, Exit)
  | `Mouse (_, pos, _) -> ({ app with mouse = Some pos }, Continue)
  | `Paste `Start -> ({ app with pasting = true }, Continue)
  | `Paste `End -> ({ app with pasting = false }, Continue)
  | `Key _ as event ->
      if app.pasting then begin
        (* Bracketed paste: literal text, no keybinding or submit
           interpretation; return/newline paste as newline chars. *)
        let text =
          if is_return event || is_newline event then Some "\n"
          else text_of_event event
        in
        match (app.dialog, text) with
        | Some dialog, Some text ->
            let dialog, _ =
              Tui_dialog.step dialog (Tui_dialog.Char text)
            in
            ({ app with dialog = Some dialog }, Continue)
        | None, Some text ->
            let tui, _ = Tui.step app.tui (Tui.Char text) in
            ({ app with tui }, Continue)
        | _, None -> (app, Continue)
      end
      else
        match app.dialog with
        | Some dialog ->
            let dialog, action =
              Tui_dialog.step dialog (dialog_key_of_event event)
            in
            (match action with
             | Tui_dialog.Continue ->
                 ({ app with dialog = Some dialog }, Continue)
             | Tui_dialog.Close -> ({ app with dialog = None }, Continue)
             | Tui_dialog.Select command ->
                 ({ app with dialog = None }, command_action command))
        | None ->
            let leader, global =
              Tui_dialog.global_step app.leader (global_key_of_event event)
            in
            (match global with
             | Tui_dialog.Open_palette ->
                 let dialog =
                   Tui_dialog.command_palette ~theme:app.tui.theme
                     ~color_enabled:app.tui.color_enabled ()
                 in
                 ({ app with dialog = Some dialog; leader }, Continue)
             | Tui_dialog.Leader_armed -> ({ app with leader }, Continue)
             | Tui_dialog.Run_command command ->
                 ({ app with leader }, command_action command)
             | Tui_dialog.Noop ->
                 if app.leader = Tui_dialog.Leader_pending then
                   (* unknown leader sequence: swallowed, as in the
                      original leader handling *)
                   ({ app with leader }, Continue)
                 else if is_shift_tab event then
                   (* agent.cycle *)
                   (app, Command "agent.cycle")
                 else
                   match tui_key_of_event event with
                   | None -> (app, Continue)
                   | Some key ->
                       let tui, action = Tui.step app.tui key in
                       let action =
                         match action with
                         | Tui.Continue -> Continue
                         | Tui.Exit -> Exit
                         | Tui.Submit text -> Submit text
                       in
                       ({ app with tui }, action))

(* Cursor cell (0-based) in the prompt input, mirroring Tui.run:
   prompt input row is height-3 (1-based), column after the border
   and padding plus the input width. Hidden while a dialog is open. *)
let cursor_of_app app =
  match app.dialog with
  | Some _ -> None
  | None ->
      let padding = if app.width < 44 then 1 else 2 in
      let x =
        padding + 1
        + (if app.tui.input = "" then 0 else Tui.text_width app.tui.input)
      in
      Some (min x (max 0 (app.width - 1)), max 0 (app.height - 4))

(* --- Term run loop --- *)

let run ?agent ?model ?provider ?variant ?directory ?theme ?color_enabled
    ?(on_command = fun _ -> true) ?(on_submit = fun _ -> ()) session =
  let directory =
    match directory with Some d -> d | None -> Sys.getcwd ()
  in
  if not (Unix.isatty Unix.stdin) then begin
    (* Non-terminal stdin: accept lines as submissions, no screen
       control, same as Tui.run. *)
    let rec lines () =
      match input_line stdin with
      | exception End_of_file -> 0
      | line ->
          let text = String.trim line in
          if text <> "" then begin
            Session.add_user session text;
            on_submit text
          end;
          lines ()
    in
    lines ()
  end
  else begin
    let tui =
      Tui.create ?agent ?model ?provider ?variant ~directory ?theme
        ?color_enabled session
    in
    (* Term.create enters the alternate screen, hides the cursor,
       enables mouse + bracketed paste and SIGWINCH resize events;
       release restores everything. *)
    let term =
      create_term ()
    in
    let width, height = Notty_unix.Term.size term in
    let app = ref (create_app ~width ~height tui) in
    let cleanup () = release_term term in
    (try
       let rec loop () =
         Notty_unix.Term.image term (image_of_app !app);
         Notty_unix.Term.cursor term (cursor_of_app !app);
         let event = Notty_unix.Term.event term in
         let next, action = step_app !app event in
         app := next;
         match action with
         | Exit -> ()
         | Continue -> loop ()
         | Submit text ->
             on_submit text;
             loop ()
         | Command command -> if on_command command then loop ()
       in
       loop ()
     with e ->
       cleanup ();
       raise e);
    cleanup ();
    0
  end
