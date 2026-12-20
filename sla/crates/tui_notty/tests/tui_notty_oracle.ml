(* Differential oracle for the tui_notty crate: drives the
   real lib/tui_notty.ml with real lib/tui.ml,
   lib/tui_theme.ml, lib/tui_util.ml and real Notty;
   unported dependencies are stub faces (message_stub.ml,
   session_stub.ml, tui_themes_stub.ml verbatim
   ansi_to_rgba, tui_dialog_stub.ml scripted face,
   notty_unix_stub.ml scripted Term, term_restore_stubs.c
   scripted C externals). Modes (argv[1]): main (default),
   reader, runlines, runlines_empty, pty, atexit,
   restorefail. The SLA harness mirrors scenario for
   scenario; env is set explicitly per scenario with
   Unix.putenv ("" for unset, which every env reader in
   tui_notty treats like unset). *)

module N = Tui_notty

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c >= 32 && Char.code c <= 126 ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s [%s]\n%!" name (esc value)
let out_raw name value = Printf.printf "%s %s\n%!" name value
let out_int name value = out_raw name (string_of_int value)
let out_bool name value = out_raw name (string_of_bool value)

let out_opt name = function
  | Some value -> out name ("some:" ^ value)
  | None -> out name "none"

let ints values = String.concat "," (List.map string_of_int values)

let set_env pairs =
  List.iter (fun (name, value) -> Unix.putenv name value) pairs

let env_names =
  [
    "TERM"; "TERM_PROGRAM"; "COLORTERM"; "OPENCODE_SYNC_OUTPUT";
    "OPENTUI_FORCE_TRUECOLOR"; "SSH_CONNECTION"; "SSH_CLIENT";
    "SSH_TTY"; "MOSH_CONNECTION"; "TMUX"; "STY"; "ZELLIJ";
    "KITTY_WINDOW_ID"; "WEZTERM_PANE"; "GHOSTTY_RESOURCES_DIR";
    "WT_SESSION"; "ALACRITTY_WINDOW_ID"; "ALACRITTY_SOCKET";
  ]

let clear_env () =
  List.iter (fun name -> Unix.putenv name "") env_names;
  Unix.putenv "HOME" "/tmp/tn_home"

(* Capture everything written to stdout (Unix.write and the
   stdout channel) while [f] runs. *)
let capture_stdout f =
  flush stdout;
  let path = Filename.temp_file "tn_capture" ".txt" in
  let fd = Unix.openfile path [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600 in
  let saved = Unix.dup Unix.stdout in
  Unix.dup2 fd Unix.stdout;
  Unix.close fd;
  (try f ()
   with e ->
     flush stdout;
     Unix.dup2 saved Unix.stdout;
     Unix.close saved;
     raise e);
  flush stdout;
  Unix.dup2 saved Unix.stdout;
  Unix.close saved;
  let ic = open_in_bin path in
  let content =
    really_input_string ic (in_channel_length ic)
  in
  close_in ic;
  Sys.remove path;
  content

let capture_stdout_full f =
  flush stdout;
  let fd =
    Unix.openfile "/dev/full" [ Unix.O_WRONLY ] 0o600
  in
  let saved = Unix.dup Unix.stdout in
  Unix.dup2 fd Unix.stdout;
  Unix.close fd;
  (try f ()
   with e ->
     Unix.dup2 saved Unix.stdout;
     Unix.close saved;
     raise e);
  Unix.dup2 saved Unix.stdout;
  Unix.close saved

let restore_log_path =
  match Sys.getenv_opt "TN_RESTORE_LOG" with
  | Some path -> path
  | None -> "/tmp/tn_restore_log.txt"

let read_restore_log () =
  if Sys.file_exists restore_log_path then begin
    let ic = open_in_bin restore_log_path in
    let content = really_input_string ic (in_channel_length ic) in
    close_in ic;
    content
  end
  else ""

let clear_restore_log () =
  let oc = open_out_bin restore_log_path in
  close_out oc

let mods_string mods =
  String.concat ","
    (List.map
       (function
         | `Shift -> "Shift" | `Meta -> "Meta" | `Ctrl -> "Ctrl")
       mods)

let key_string = function
  | `Escape -> "Escape"
  | `Enter -> "Enter"
  | `Tab -> "Tab"
  | `Backspace -> "Backspace"
  | `Insert -> "Insert"
  | `Delete -> "Delete"
  | `Home -> "Home"
  | `End -> "End"
  | `Arrow `Up -> "Arrow Up"
  | `Arrow `Down -> "Arrow Down"
  | `Arrow `Left -> "Arrow Left"
  | `Arrow `Right -> "Arrow Right"
  | `Page `Up -> "Page Up"
  | `Page `Down -> "Page Down"
  | `Function n -> Printf.sprintf "Function %d" n
  | `Uchar u -> Printf.sprintf "Uchar %d" (Uchar.to_int u)
  | `ASCII c -> Printf.sprintf "ASCII %d" (Char.code c)

let button_string = function
  | `Left -> "Left"
  | `Middle -> "Middle"
  | `Right -> "Right"
  | `Scroll `Up -> "ScrollUp"
  | `Scroll `Down -> "ScrollDown"

let event_string (event : N.term_event) =
  match event with
  | `Key (key, mods) ->
      Printf.sprintf "key %s [%s]" (key_string key) (mods_string mods)
  | `Mouse (kind, (x, y), mods) ->
      let kind =
        match kind with
        | `Press button -> "Press " ^ button_string button
        | `Drag -> "Drag"
        | `Release -> "Release"
      in
      Printf.sprintf "mouse %s %d,%d [%s]" kind x y (mods_string mods)
  | `Paste `Start -> "paste Start"
  | `Paste `End -> "paste End"
  | `Resize (w, h) -> Printf.sprintf "resize %dx%d" w h
  | `End -> "end"
  | `Hover (x, y) -> Printf.sprintf "hover %d,%d" x y

let out_event name event = out name (event_string event)

let out_event_opt name = function
  | Some event -> out name ("some:" ^ event_string event)
  | None -> out name "none"

let image_summary name image =
  out_int (name ^ "_width") (Notty.I.width image);
  out_int (name ^ "_height") (Notty.I.height image);
  out (name ^ "_ansi")
    (N.render_to_string ~cap:Notty.Cap.ansi
       ~width:(Notty.I.width image + 2)
       ~height:(Notty.I.height image + 1) image);
  out (name ^ "_dumb")
    (N.render_to_string ~width:(Notty.I.width image + 2)
       ~height:(Notty.I.height image + 1) image)

let sgr_state_summary name ?default_bg state =
  let attr = N.attr_of_sgr_state ?default_bg state in
  let image = Notty.I.string attr "X" in
  out (name ^ "_attr")
    (N.render_to_string ~cap:Notty.Cap.ansi ~width:1 ~height:1 image);
  out_raw (name ^ "_flags")
    (Printf.sprintf "bold=%b italic=%b underline=%b blink=%b reverse=%b"
       state.N.sgr_bold state.sgr_italic state.sgr_underline
       state.sgr_blink state.sgr_reverse)

let make_tui ?(input = "") () =
  let state =
    Tui.create ~directory:"/tmp/tn_home/proj" (Session.make [])
  in
  { state with placeholder_index = 0; input }

let globals_summary prefix =
  out_opt (prefix ^ "_sync_reported")
    (Option.map string_of_bool !N.sync_reported);
  out_bool (prefix ^ "_caps_answered") !N.caps_answered;
  out_raw (prefix ^ "_caps_modes")
    (String.concat ","
       (List.map
          (fun mode ->
            Printf.sprintf "%d=%b" mode (N.caps_mode_supported mode))
          [ 1004; 1016; 2004; 2026; 2027; 2031; 9999 ]));
  out_bool (prefix ^ "_truecolor") !N.truecolor_reported;
  out_opt (prefix ^ "_terminal_version") !N.terminal_version;
  out_opt (prefix ^ "_kitty_flags")
    (Option.map string_of_int !N.kitty_keyboard_flags);
  out_bool (prefix ^ "_kitty_graphics") !N.kitty_graphics_reported;
  out_bool (prefix ^ "_focused") !N.terminal_focused;
  out_bool (prefix ^ "_focus_repaint") !N.focus_repaint_pending;
  out_opt (prefix ^ "_color_scheme")
    (Option.map string_of_int !N.color_scheme_reported)

let section_pure () =
  List.iteri
    (fun i v -> out_int (Printf.sprintf "clamp[%d]" i) (N.clamp_channel v))
    [ -5; 0; 128; 255; 300 ];
  List.iteri
    (fun i raw ->
      out_raw (Printf.sprintf "sgr_params[%d]" i)
        (ints (N.parse_sgr_params raw)))
    [
      ""; "0"; "1;38;2;1;2;3"; "38:2::10:20:30"; "48:5:196";
      "38:5:9"; "a;b"; ";"; "1;;3"; "38:2:1:2"; "1:2:3";
      "-1;+5"; " 1;2"; "38:2:1:2:3:4"; "4:3"; "0x10;010";
    ];
  List.iteri
    (fun i params ->
      sgr_state_summary
        (Printf.sprintf "sgr_apply[%d]" i)
        (N.sgr_apply N.sgr_empty params))
    [
      [ 1; 3; 4; 5; 7; 2; 9 ];
      [ 38; 2; 10; 20; 30; 48; 2; 200; 210; 220 ];
      [ 38; 5; 196; 48; 5; 16 ];
      [ 31; 42; 91; 102 ];
      [ 38; 2; 300; -5; 128 ];
      [ 38; 5; 999 ];
      [ 1; 22; 3; 23; 4; 24; 5; 25; 7; 27 ];
      [ 31; 39; 41; 49 ];
      [ 38; 2; 1 ];
      [ 38; 5 ];
      [ 999; 1 ];
      [ 0; 1 ];
      [ 48; 2; 1; 2; 3; 0; 3 ];
    ];
  sgr_state_summary "sgr_default_bg"
    ~default_bg:(Notty.A.rgb_888 ~r:1 ~g:2 ~b:3)
    (N.sgr_apply N.sgr_empty [ 31 ]);
  List.iteri
    (fun i (col, text) ->
      let sanitized, next_col = N.sanitize_segment ~col text in
      out (Printf.sprintf "sanitize[%d]" i) sanitized;
      out_int (Printf.sprintf "sanitize_col[%d]" i) next_col)
    [
      (0, "hello");
      (0, "a\tb");
      (7, "\tx");
      (8, "\tx");
      (0, "a\001b\127c\031d");
      (0, "a\194\133b\194\159c");
      (0, "a\255b\195");
      (0, "a\226\130");
      (0, "\228\184\173\230\150\135x");
      (3, "e\204\129\tz");
      (0, "");
      (0, "\240\159\152\128y");
    ];
  let img_a = Notty.I.string Notty.A.empty "ab" in
  let img_b = Notty.I.string Notty.A.empty "c" in
  let img_c = Notty.I.char Notty.A.empty 'x' 3 2 in
  image_summary "vcat_balanced"
    (N.vcat_balanced [ img_a; Notty.I.empty; img_b; img_c ]);
  image_summary "hcat_balanced"
    (N.hcat_balanced [ img_a; Notty.I.empty; img_b; img_c ]);
  image_summary "vcat_empty" (N.vcat_balanced []);
  image_summary "hcat_single" (N.hcat_balanced [ img_b ]);
  List.iteri
    (fun i line -> image_summary (Printf.sprintf "line[%d]" i)
        (N.image_of_line line))
    [
      "hello";
      "\027[1;38;2;255;0;0;48;2;0;0;255mred\027[0m plain";
      "\027[48;2;10;20;30m  \027[38;2;1;2;3mA\027[0m\027[38;2;4;5;6mB\027[0m  \027[0m";
      "\027[48;2;10;20;30mAB\027[7mCD\027[27mEF\027[0mGH";
      "\027[31mred\027[32mgreen\027[0mplain";
      "\027[38:2::10:20:30mcolon\027[0m";
      "\027[38;5;196m256\027[48;5;240m bg\027[0m";
      "\027[2mdim\027[9mstrike\027[0m";
      "\027[999munknown\027[0m";
      "\027[31mno reset";
      "before\027[31";
      "a\tb\001c";
      "\228\184\173\230\150\135\027[1mbold\027[0m";
      "e\204\129 combined";
      "";
      "\027[0m\027[0m";
      "\027[mempty params\027[0m";
      "pre\027[?25lmid\027[0mpost";
      "\027[1;3;4;5;7mall styles\027[22;23;24;25;27moff\027[0m";
      "\240\159\152\128 emoji";
      "a\255b";
    ];
  image_summary "line_default_bg"
    (N.image_of_line
       ~default_bg:(Notty.A.rgb_888 ~r:9 ~g:8 ~b:7)
       "plain \027[31mred\027[0m");
  let cached = N.image_of_line "cache me \027[32mgreen\027[0m" in
  image_summary "line_cache_first" cached;
  image_summary "line_cache_second"
    (N.image_of_line "cache me \027[32mgreen\027[0m");
  image_summary "line_cache_bg"
    (N.image_of_line
       ~default_bg:(Notty.A.rgb_888 ~r:1 ~g:1 ~b:1)
       "cache me \027[32mgreen\027[0m");
  image_summary "line_cache_back"
    (N.image_of_line "cache me \027[32mgreen\027[0m");
  let long_line = String.make 5000 'x' in
  let long_image = N.image_of_line long_line in
  out_int "line_long_width" (Notty.I.width long_image);
  out_int "line_long_dumb_len"
    (String.length
       (N.render_to_string ~width:5000 ~height:1 long_image));
  List.iteri
    (fun i color ->
      let image =
        Notty.I.string (Notty.A.(empty ++ fg (N.notty_color color))) "X"
      in
      out (Printf.sprintf "notty_color[%d]" i)
        (N.render_to_string ~cap:Notty.Cap.ansi ~width:1 ~height:1
           image))
    [
      Tui_theme.rgb 10 20 30;
      { Tui_theme.r = 300; g = -5; b = 128; a = 255 };
      Tui_theme.rgb 0 0 0;
    ];
  List.iteri
    (fun i text ->
      out_raw (Printf.sprintf "url_ranges[%d]" i)
        (String.concat ";"
           (List.map
              (fun (start, stop, href) ->
                Printf.sprintf "%d-%d:%s" start stop (esc href))
              (N.url_ranges text))))
    [
      "see https://example.com/path?q=1. end";
      "http://a.b and https://c.d/e)";
      "no links here";
      "https://";
      "https://x";
      "(https://example.com/a(b))";
      "mail https://example.com, next";
      "\"https://quoted.example/x\"";
      "https://example.com/a;b:c!d?e]";
      "http://a https://b http://";
    ];
  out "osc8" (N.osc8 ~href:"https://example.com" "click");
  let link_lines =
    [ "go https://example.com now"; "\228\184\173 https://a.b/x end" ]
  in
  List.iteri
    (fun i (x, y) ->
      out_opt (Printf.sprintf "link_at[%d]" i)
        (N.link_at_lines link_lines ~x ~y))
    [
      (0, 0); (3, 0); (10, 0); (21, 0); (22, 0); (3, 1); (2, 1);
      (0, 2); (0, -1);
    ];
  image_summary "lines_plain"
    (N.image_of_lines [ "abc"; "d"; "efgh" ]);
  image_summary "lines_width_height"
    (N.image_of_lines ~width:6 ~height:5 [ "abc"; "d" ]);
  image_summary "lines_empty" (N.image_of_lines []);
  image_summary "lines_empty_sized"
    (N.image_of_lines ~width:4 ~height:2 []);
  image_summary "lines_width0"
    (N.image_of_lines ~width:0 ~height:2 [ "abc" ]);
  image_summary "lines_negative"
    (N.image_of_lines ~width:(-3) ~height:1 [ "abc" ]);
  image_summary "lines_default_bg"
    (N.image_of_lines
       ~default_bg:(Notty.A.rgb_888 ~r:5 ~g:6 ~b:7)
       ~width:5 ~height:3 [ "\027[31mab\027[0m" ]);
  List.iteri
    (fun i v -> out_int (Printf.sprintf "dim_channel[%d]" i)
        (N.dim_channel v))
    [ -5; 0; 100; 255; 300 ];
  let dimmed_color = N.dim_color (Tui_theme.rgb 255 128 0) in
  out_raw "dim_color"
    (Printf.sprintf "%d,%d,%d,%d" dimmed_color.r dimmed_color.g
       dimmed_color.b dimmed_color.a);
  List.iteri
    (fun i line -> out (Printf.sprintf "dim_line[%d]" i) (N.dim_line line))
    [
      "\027[38;2;255;128;0;48;2;10;20;30mtext\027[0m";
      "\027[38;5;196m256\027[0m";
      "plain";
      "\027[38:2::255:0:0mcolon\027[0m";
      "pre\027[31";
      "\027[1mbold\027[0m";
    ];
  out_raw "dim_lines"
    (String.concat "|" (List.map esc
       (N.dim_lines [ "\027[38;2;255;0;0ma\027[0m"; "b" ])));
  image_summary "dim_image"
    (N.dim_image_of_lines
       ~default_bg:(Tui_theme.rgb 100 100 100)
       ~width:6 ~height:2
       [ "\027[38;2;255;255;255mhi\027[0m" ]);
  image_summary "image_of_state" (N.image_of_state ~width:40 ~height:12 (make_tui ()));
  image_summary "image_of_dialog"
    (N.image_of_dialog ~width:40 ~height:12
       (Tui_dialog.command_palette ()));
  let clip_image = N.image_of_lines [ "abcdef"; "ghijkl" ] in
  out "render_clip_ansi"
    (N.render_to_string ~cap:Notty.Cap.ansi ~width:3 ~height:1
       clip_image);
  out "render_clip_dumb"
    (N.render_to_string ~width:3 ~height:3 clip_image);
  out "render_zero"
    (N.render_to_string ~cap:Notty.Cap.ansi ~width:0 ~height:0
       clip_image);
  out "render_height0"
    (N.render_to_string ~width:4 ~height:0 clip_image)

let section_frame () =
  let env_cases =
    [
      [];
      [ ("TERM", "xterm-kitty") ];
      [ ("TERM", "xterm-256color") ];
      [ ("TERM", "tmux-256color") ];
      [ ("TMUX", "1"); ("TERM", "xterm-kitty") ];
      [ ("OPENCODE_SYNC_OUTPUT", "1"); ("TMUX", "1") ];
      [ ("OPENCODE_SYNC_OUTPUT", "0"); ("TERM", "xterm-kitty") ];
      [ ("OPENCODE_SYNC_OUTPUT", "yes"); ("TERM", "xterm-kitty") ];
      [ ("TERM_PROGRAM", "iTerm.app") ];
      [ ("TERM_PROGRAM", "Apple_Terminal") ];
      [ ("WT_SESSION", "1") ];
      [ ("SSH_CONNECTION", "x"); ("TERM_PROGRAM", "iTerm.app") ];
      [ ("COLORTERM", "truecolor") ];
      [ ("COLORTERM", "yes"); ("SSH_TTY", "/dev/pts/0") ];
      [ ("TERM", "screen-256color"); ("COLORTERM", "truecolor") ];
      [ ("TERM", "screen-256color"); ("TMUX", "1");
        ("COLORTERM", "truecolor") ];
      [ ("OPENTUI_FORCE_TRUECOLOR", "1"); ("TERM", "screen") ];
      [ ("OPENTUI_FORCE_TRUECOLOR", "0"); ("TERM", "alacritty") ];
      [ ("TERM", "foot") ];
      [ ("ALACRITTY_SOCKET", "/tmp/a") ];
      [ ("TERM_PROGRAM", "WarpTerminal") ];
      [ ("STY", "1"); ("COLORTERM", "24bit") ];
      [ ("ZELLIJ", "0"); ("TERM", "wezterm") ];
      [ ("MOSH_CONNECTION", "1"); ("TERM", "xterm-ghostty") ];
    ]
  in
  List.iteri
    (fun i pairs ->
      clear_env ();
      set_env pairs;
      out_bool (Printf.sprintf "env_sync[%d]" i)
        (N.synchronized_output ());
      out_bool (Printf.sprintf "env_truecolor[%d]" i)
        (N.truecolor_terminal ()))
    env_cases;
  List.iteri
    (fun i v -> out_int (Printf.sprintf "quantize_comp[%d]" i)
        (N.quantize_component v))
    [ 0; 47; 48; 114; 115; 200; 255 ];
  List.iteri
    (fun i (r, g, b) -> out_int (Printf.sprintf "quantize_rgb[%d]" i)
        (N.quantize_rgb r g b))
    [
      (0, 0, 0); (128, 128, 128); (255, 0, 0); (8, 8, 8);
      (248, 248, 248); (10, 20, 30); (95, 135, 175);
    ];
  clear_env ();
  List.iteri
    (fun i seq -> out (Printf.sprintf "quantize_sgr[%d]" i)
        (N.quantize_sgr seq))
    [
      "\027[38;2;128;128;128m";
      "\027[1;38;2;255;0;0;48;2;0;0;255m";
      "\027[38;5;196m";
      "\027[38;2;a;b;cm";
      "\027[0m";
    ];
  set_env [ ("COLORTERM", "truecolor") ];
  out "quantize_sgr_truecolor" (N.quantize_sgr "\027[38;2;1;2;3m");
  clear_env ();
  List.iteri
    (fun i text -> out (Printf.sprintf "dedup_sgr[%d]" i)
        (N.dedup_sgr text))
    [
      "\027[31mred\027[31mmore\027[32mgreen\027[31mback";
      "\027[?25l\027[31mx\027[?25h\027[31my";
      "plain";
      "\027[38;2;128;128;128mgray\027[38;2;128;128;128mmore";
      "\027[0m\027[0m";
    ];
  out "strip_erase" (N.strip_erase "a\027[K b\027[Kc\027[0m");
  let frame_image =
    N.image_of_lines
      ~default_bg:(Notty.A.rgb_888 ~r:1 ~g:2 ~b:3)
      ~width:8 ~height:3 [ "\027[31mab\027[0m"; "cdefghij" ]
  in
  out_raw "frame_rows"
    (String.concat "|" (List.map esc
       (Array.to_list (N.frame_rows ~width:8 ~height:3 frame_image))));
  List.iteri
    (fun i row ->
      out_raw (Printf.sprintf "row_tokens[%d]" i)
        (String.concat ";"
           (List.map
              (fun (token : N.row_token) ->
                Printf.sprintf "%s:%d:%b" (esc token.text)
                  token.cells token.escape)
              (N.row_tokens row))))
    [
      "\027[31mab\027[0mc";
      "a\228\184\173b";
      "e\204\129x";
      "";
      "\027[?25lab";
    ];
  List.iteri
    (fun i (row, width) ->
      match N.row_cells row width with
      | None -> out_raw (Printf.sprintf "row_cells[%d]" i) "none"
      | Some cells ->
          out_raw (Printf.sprintf "row_cells[%d]" i)
            (String.concat ";"
               (Array.to_list
                  (Array.map
                     (fun (cell : N.row_cell) ->
                       Printf.sprintf "%s|%s|%b" (esc cell.ctext)
                         (esc cell.cstyle) cell.cwide)
                     cells))))
    [
      ("\027[31mab\027[0mcd", 4);
      ("a\228\184\173b", 4);
      ("abc", 4);
      ("abcde", 4);
      ("e\204\129xy", 3);
      ("\204\129xy", 2);
    ];
  let styled_row text =
    "\027[0;38;2;255;255;255m" ^ text ^ "\027[0m"
  in
  List.iteri
    (fun i (prev, row, width) ->
      out (Printf.sprintf "row_span[%d]" i)
        (N.row_span_output ~width ~y:2 prev row))
    [
      (styled_row "abcdefghij", styled_row "abcXefghij", 10);
      (styled_row "abcdefghij", styled_row "XbcdefghiY", 10);
      (styled_row "abcdefghij", styled_row "abcdefghij", 10);
      ("\027[31mabcdefghij\027[0m", "\027[32mabcdefghij\027[0m", 10);
      ("abc", "abcd", 10);
      (styled_row "a\228\184\173bcdefg",
       styled_row "a\228\184\173Xcdefg", 9);
      (styled_row "abcdefghij", styled_row "abXYefghij", 10);
    ];
  clear_env ();
  set_env [ ("OPENCODE_SYNC_OUTPUT", "1") ];
  let diff = N.create_frame_diff () in
  let img1 =
    N.image_of_lines ~width:10 ~height:3 [ "hello"; "world" ]
  in
  out "diff_full"
    (N.diff_frame_output diff ~width:10 ~height:3 img1
       ~cursor:(Some (2, 1)));
  out "diff_unchanged"
    (N.diff_frame_output diff ~width:10 ~height:3 img1
       ~cursor:(Some (2, 1)));
  let img2 =
    N.image_of_lines ~width:10 ~height:3 [ "hello"; "worle" ]
  in
  out "diff_changed"
    (N.diff_frame_output diff ~width:10 ~height:3 img2
       ~cursor:(Some (2, 1)));
  out "diff_cursor_move"
    (N.diff_frame_output diff ~width:10 ~height:3 img2
       ~cursor:(Some (3, 1)));
  out "diff_cursor_style"
    (N.diff_frame_output ~cursor_style:5 diff ~width:10 ~height:3
       img2 ~cursor:(Some (3, 1)));
  out "diff_cursor_none"
    (N.diff_frame_output diff ~width:10 ~height:3 img2 ~cursor:None);
  N.invalidate_frame diff;
  set_env [ ("OPENCODE_SYNC_OUTPUT", "0") ];
  out "diff_invalidated_nosync"
    (N.diff_frame_output diff ~width:10 ~height:3 img2 ~cursor:None);
  out "diff_resize"
    (N.diff_frame_output diff ~width:8 ~height:2 img2
       ~cursor:(Some (0, 0)));
  clear_env ();
  out "write_frame_capture"
    (capture_stdout (fun () -> N.write_frame "frame-bytes\027[0m"));
  out "write_frame_empty"
    (capture_stdout (fun () -> N.write_frame ""));
  capture_stdout_full (fun () -> N.write_frame "lost");
  out_raw "write_frame_full" "no-raise";
  globals_summary "caps_initial";
  out_bool "take_focus_initial" (N.take_focus_repaint ());
  N.note_caps_mode 2026 1;
  N.note_caps_mode 1004 0;
  N.note_caps_mode 2004 2;
  globals_summary "caps_modes";
  out_bool "sync_after_mode" (N.synchronized_output ());
  N.note_caps_mode 2026 0;
  out_bool "sync_after_mode0" (N.synchronized_output ());
  N.note_sync_reported true;
  out_bool "sync_after_note" (N.synchronized_output ());
  N.note_caps_answered ();
  List.iteri
    (fun i text -> out (Printf.sprintf "hex_decode[%d]" i)
        (N.hex_decode text))
    [ "524742"; "5463"; "zz"; "4"; "4a4B"; "" ];
  N.note_xtgettcap "1+r524742=1";
  globals_summary "caps_xtgettcap";
  out_bool "truecolor_after_xtgettcap" (N.truecolor_terminal ());
  N.note_xtgettcap "0+r524742";
  N.note_xtgettcap "1+r585858=1";
  N.note_xtversion ">|kitty 0.30";
  globals_summary "caps_xtversion";
  N.note_xtversion ">|unknownterm 1.0";
  globals_summary "caps_xtversion_unknown";
  N.note_xtversion "garbage";
  out "caps_query" N.caps_query;
  out "restore_sequence" N.restore_sequence

let tui_key_string = function
  | Tui.Char text -> "Char " ^ esc text
  | Tui.Enter -> "Enter"
  | Tui.Backspace -> "Backspace"
  | Tui.Ctrl_c -> "Ctrl_c"
  | Tui.Ctrl_d -> "Ctrl_d"
  | Tui.Ctrl_l -> "Ctrl_l"
  | Tui.Escape -> "Escape"
  | Tui.Other -> "Other"

let dialog_key_string = function
  | Tui_dialog.Char text -> "Char " ^ esc text
  | Tui_dialog.Enter -> "Enter"
  | Tui_dialog.Escape -> "Escape"
  | Tui_dialog.Up -> "Up"
  | Tui_dialog.Down -> "Down"
  | Tui_dialog.Left -> "Left"
  | Tui_dialog.Right -> "Right"
  | Tui_dialog.Ctrl_p -> "Ctrl_p"
  | Tui_dialog.Ctrl_n -> "Ctrl_n"
  | Tui_dialog.Page_up -> "Page_up"
  | Tui_dialog.Page_down -> "Page_down"
  | Tui_dialog.Home -> "Home"
  | Tui_dialog.End -> "End"
  | Tui_dialog.Backspace -> "Backspace"
  | Tui_dialog.Ctrl_c -> "Ctrl_c"
  | Tui_dialog.Ctrl_r -> "Ctrl_r"
  | Tui_dialog.Ctrl_d -> "Ctrl_d"
  | Tui_dialog.Tab -> "Tab"
  | Tui_dialog.Other -> "Other"

let key_events : Notty.Unescape.event list =
  [
    `Key (`ASCII 'M', [ `Ctrl ]);
    `Key (`ASCII 'm', [ `Ctrl ]);
    `Key (`ASCII 'M', [ `Ctrl; `Shift ]);
    `Key (`Enter, []);
    `Key (`Enter, [ `Shift ]);
    `Key (`ASCII 'C', [ `Ctrl ]);
    `Key (`ASCII 'c', [ `Ctrl ]);
    `Key (`ASCII 'D', [ `Ctrl ]);
    `Key (`ASCII 'L', [ `Ctrl ]);
    `Key (`ASCII 'P', [ `Ctrl ]);
    `Key (`ASCII 'N', [ `Ctrl ]);
    `Key (`ASCII 'R', [ `Ctrl ]);
    `Key (`ASCII 'X', [ `Ctrl ]);
    `Key (`Escape, []);
    `Key (`Escape, [ `Meta ]);
    `Key (`Backspace, []);
    `Key (`Tab, []);
    `Key (`Tab, [ `Shift ]);
    `Key (`Arrow `Up, []);
    `Key (`Arrow `Down, [ `Ctrl ]);
    `Key (`Arrow `Left, []);
    `Key (`Arrow `Right, []);
    `Key (`Page `Up, []);
    `Key (`Page `Down, []);
    `Key (`Home, []);
    `Key (`End, []);
    `Key (`Insert, []);
    `Key (`Delete, []);
    `Key (`Function 5, []);
    `Key (`ASCII 'a', []);
    `Key (`ASCII 'A', [ `Shift ]);
    `Key (`ASCII 'a', [ `Meta ]);
    `Key (`Uchar (Uchar.of_int 0x4E2D), []);
    `Key (`Uchar (Uchar.of_int 0x1F600), [ `Shift ]);
    `Mouse (`Press `Left, (3, 4), []);
    `Paste `Start;
  ]

let section_keys () =
  out_bool "has_mod_yes" (N.has_mod [ `Shift; `Ctrl ] `Ctrl);
  out_bool "has_mod_no" (N.has_mod [ `Shift ] `Ctrl);
  List.iteri
    (fun i cp ->
      out (Printf.sprintf "utf8_uchar[%d]" i)
        (N.utf8_of_uchar (Uchar.of_int cp)))
    [ 0x41; 0xE9; 0x4E2D; 0x1F600; 0x7FF; 0x800; 0xFFFF; 0x10000 ];
  List.iteri
    (fun i event ->
      out_raw (Printf.sprintf "key_flags[%d]" i)
        (Printf.sprintf "return=%b newline=%b ctrl_c=%b shift_tab=%b"
           (N.is_return event) (N.is_newline event)
           (N.is_ctrl 'c' event) (N.is_shift_tab event));
      out_opt (Printf.sprintf "text_of[%d]" i) (N.text_of_event event);
      out_opt (Printf.sprintf "tui_key[%d]" i)
        (Option.map tui_key_string (N.tui_key_of_event event));
      out_raw (Printf.sprintf "dialog_key[%d]" i)
        (dialog_key_string (N.dialog_key_of_event event));
      out_raw (Printf.sprintf "global_key[%d]" i)
        (dialog_key_string (N.global_key_of_event event)))
    key_events;
  List.iteri
    (fun i wire ->
      out_raw (Printf.sprintf "kitty_mods[%d]" i)
        (mods_string (N.kitty_mods wire)))
    [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 17; 33; 64; 100 ];
  List.iteri
    (fun i (cp, wire) ->
      out_event_opt (Printf.sprintf "kitty_key[%d]" i)
        (Option.map (fun e -> (e :> N.term_event))
           (N.kitty_key_event cp wire)))
    [
      (27, 1); (13, 1); (13, 2); (13, 5); (9, 2); (127, 1);
      (57399, 1); (57400, 1); (57408, 1); (57409, 1); (57414, 1);
      (57414, 3); (57344, 1); (57345, 1); (57348, 1); (57350, 5);
      (57354, 1); (57356, 1); (57364, 1); (57398, 1); (57399, 5);
      (97, 1); (97, 2); (97, 5); (65, 2); (0x4E2D, 1);
      (0x1F600, 1); (31, 1); (0x110000, 1); (128, 1);
    ];
  List.iteri
    (fun i (body, final) ->
      out_event_opt (Printf.sprintf "kitty_csi[%d]" i)
        (Option.map (fun e -> (e :> N.term_event))
           (N.parse_kitty_csi body final)))
    [
      ("97", 'u'); ("97;5", 'u'); ("97:65;2", 'u'); ("13;2", 'u');
      ("97;5:3", 'u'); ("97;5:1", 'u'); ("1;5", 'A'); ("1;5:3", 'B');
      ("1", 'Z'); ("1;2", 'Z'); ("", 'A'); ("2", 'A');
      ("3;5:1", '~'); ("3", '~'); ("5:1", '~'); ("11:1", '~');
      ("23;5:2", '~'); ("200", '~'); ("1;5", 'P'); ("1;5", 'E');
      ("57414", 'u'); (";5", 'u'); ("abc", 'u');
    ];
  out_bool "release_sentinel"
    (N.is_release_sentinel (`Key (`ASCII '\000', [])));
  out_bool "release_sentinel_no"
    (N.is_release_sentinel (`Key (`ASCII 'a', [])))

let app_summary name app action =
  let dialog =
    match app.N.dialog with
    | Some dialog ->
        Printf.sprintf "%s/%s/%d" dialog.Tui_dialog.name
          (esc dialog.filter) dialog.selected
    | None -> "none"
  in
  let leader =
    match app.leader with
    | Tui_dialog.Idle -> "idle"
    | Tui_dialog.Leader_pending _ -> "pending"
  in
  let mouse =
    match app.mouse with
    | Some (x, y) -> Printf.sprintf "%d,%d" x y
    | None -> "none"
  in
  let action =
    match action with
    | N.Continue -> "Continue"
    | N.Exit -> "Exit"
    | N.Submit text -> "Submit " ^ esc text
    | N.Command command -> "Command " ^ esc command
  in
  out_raw name
    (Printf.sprintf
       "w=%d h=%d pasting=%b mouse=%s dialog=%s leader=%s input=%s action=%s"
       app.width app.height app.pasting mouse dialog leader
       (esc app.tui.input) action)

let section_app () =
  let app = N.create_app ~width:40 ~height:12 (make_tui ()) in
  app_summary "app_create" app N.Continue;
  let app_small = N.create_app ~width:1 ~height:1 (make_tui ()) in
  app_summary "app_create_small" app_small N.Continue;
  let app_default = N.create_app (make_tui ()) in
  app_summary "app_create_default" app_default N.Continue;
  image_summary "image_of_app" (N.image_of_app app);
  out_raw "command_action_exit"
    (match N.command_action "app.exit" with
     | N.Exit -> "Exit" | _ -> "other");
  out_raw "command_action_other"
    (match N.command_action "session.new" with
     | N.Command command -> "Command " ^ command | _ -> "other");
  List.iteri
    (fun i (width, height, input, dialog) ->
      let base = N.create_app ~width ~height (make_tui ~input ()) in
      let app =
        if dialog then
          { base with dialog = Some (Tui_dialog.command_palette ()) }
        else base
      in
      out_opt (Printf.sprintf "cursor[%d]" i)
        (Option.map
           (fun (x, y) -> Printf.sprintf "%d,%d" x y)
           (N.cursor_of_app app)))
    [
      (80, 24, "", false); (80, 24, "hello", false);
      (40, 12, "hi", false); (10, 6, "0123456789abcdef", false);
      (80, 24, "hi", true); (44, 10, "", false);
      (43, 10, "", false);
    ];
  let events : N.term_event list =
    [
      `Key (`ASCII 'h', []);
      `Key (`ASCII 'i', []);
      `Key (`ASCII 'M', [ `Ctrl ]);
      `Key (`ASCII 'x', []);
      `Key (`Backspace, []);
      `Key (`Tab, [ `Shift ]);
      `Resize (50, 15);
      `Mouse (`Press `Left, (3, 4), []);
      `Hover (7, 8);
      `Key (`ASCII 'P', [ `Ctrl ]);
      `Key (`Arrow `Down, []);
      `Key (`ASCII 'a', []);
      `Key (`ASCII 'M', [ `Ctrl ]);
      `Key (`ASCII 'P', [ `Ctrl ]);
      `Key (`Escape, []);
      `Key (`ASCII 'P', [ `Ctrl ]);
      `Key (`ASCII 'C', [ `Ctrl ]);
      `Key (`ASCII 'X', [ `Ctrl ]);
      `Key (`ASCII 'n', []);
      `Key (`ASCII 'X', [ `Ctrl ]);
      `Key (`ASCII 'z', []);
      `Key (`ASCII 'X', [ `Ctrl ]);
      `Key (`Arrow `Up, []);
      `Key (`ASCII 'q', []);
      `Paste `Start;
      `Key (`ASCII 'p', []);
      `Key (`Enter, []);
      `Key (`ASCII 'C', [ `Ctrl ]);
      `Paste `End;
      `Key (`ASCII 'C', [ `Ctrl ]);
    ]
  in
  let app = ref (N.create_app ~width:40 ~height:12 (make_tui ())) in
  List.iteri
    (fun i event ->
      let next, action = N.step_app !app event in
      app := next;
      app_summary (Printf.sprintf "step_app[%d]" i) next action)
    events;
  let dialog_app =
    {
      (N.create_app ~width:40 ~height:12 (make_tui ())) with
      dialog =
        Some
          (Tui_dialog.make ~name:"test" ~filter:"ab" ~selected:1 ());
    }
  in
  image_summary "image_of_app_dialog" (N.image_of_app dialog_app);
  let dialog_events : N.term_event list =
    [
      `Paste `Start;
      `Key (`ASCII 'c', []);
      `Paste `End;
      `Key (`ASCII 'C', [ `Ctrl ]);
      `Key (`ASCII 'C', [ `Ctrl ]);
    ]
  in
  let app = ref dialog_app in
  List.iteri
    (fun i event ->
      let next, action = N.step_app !app event in
      app := next;
      app_summary (Printf.sprintf "step_dialog[%d]" i) next action)
    dialog_events;
  let end_app, end_action = N.step_app !app `End in
  app_summary "step_end" end_app end_action

let drain_decoder name decoder =
  let rec go acc =
    match N.decoder_next decoder with
    | Some event -> go (event_string event :: acc)
    | None -> List.rev acc
  in
  out_raw name (String.concat ";" (go []));
  out_bool (name ^ "_pending") (N.decoder_pending decoder)

let section_decoder () =
  let fresh = N.create_input_decoder () in
  out_event_opt "decoder_fresh_next" (N.decoder_next fresh);
  out_bool "decoder_fresh_pending" (N.decoder_pending fresh);
  let decoder = N.create_input_decoder () in
  let chunks =
    [
      "hi";
      "\027[97;5u";
      "\027[97;5:3u\027[13u";
      "\027[?2026;1$y";
      "\027[?1004;0$y\027[?62c";
      "\027[?5u";
      "\027[?997;2n";
      "\027[I";
      "\027[O";
      "\027P1+r524742=1\027\\";
      "\027P>|ghostty 1.0\027\\";
      "\027_Gi=31;OK\027\\";
      "\027[<35;10;5M";
      "\027[<35;11;5M\027[<35;12;5M";
      "\027[<0;10;5M\027[<32;11;5M\027[<0;11;5m";
      "\027[<64;1;1M\027[<65;1;1M";
      "\027[200~pasted\027[201~";
      "\027[A\027[1;5B\027[Z\027[5~\027[6;5~";
      "\027a";
      "\027\027";
      "\001\004\127\t\n\r";
      "\228\184\173\230\150\135";
      "a\255b";
      "\027[97;";
      "5u";
      "\027P1+r5463";
      "=1\027\\";
      "\027";
      "[98u";
      "\027[Mb!!";
      "\027OP\027OH";
      "\194\155[A";
      "end";
    ]
  in
  List.iteri
    (fun i chunk ->
      N.decoder_feed decoder chunk;
      drain_decoder (Printf.sprintf "decoder[%d]" i) decoder)
    chunks;
  globals_summary "decoder_globals";
  out_bool "take_focus_after" (N.take_focus_repaint ());
  out_bool "take_focus_again" (N.take_focus_repaint ());
  out "kitty_push" N.kitty_push;
  out "kitty_pop" N.kitty_pop;
  out "write_stdout_capture"
    (capture_stdout (fun () -> N.write_stdout "early-bytes"))

let section_term () =
  clear_restore_log ();
  Notty_unix.stub_clear_log ();
  N.install_term_restore ();
  out "restore_log_install" (read_restore_log ());
  out_bool "term_active_initial" !N.term_active;
  let active_created = ref false in
  let written =
    capture_stdout (fun () ->
        let term = N.create_term () in
        active_created := !N.term_active;
        N.release_term term)
  in
  out_bool "term_active_created" !active_created;
  out "term_stdout" written;
  out_bool "term_active_released" !N.term_active;
  out "restore_log_after" (read_restore_log ());
  out_raw "term_log"
    (String.concat "|" (Notty_unix.stub_log ()));
  Notty_unix.stub_clear_log ();
  let written2 =
    capture_stdout (fun () ->
        let term = N.create_term ~mouse:false () in
        N.resume_term term;
        N.release_term term)
  in
  out "term_stdout_nomouse" written2;
  out_raw "term_log_nomouse"
    (String.concat "|" (Notty_unix.stub_log ()));
  out "restore_log_final" (read_restore_log ());
  out_opt "saved_tc"
    (Option.map (fun _ -> "some") !N.saved_tc)

let mode_main () =
  clear_env ();
  clear_restore_log ();
  section_pure ();
  section_frame ();
  section_keys ();
  section_app ();
  section_decoder ();
  section_term ()

let mode_reader () =
  clear_env ();
  clear_restore_log ();
  Notty_unix.stub_set_size (80, 24);
  Notty_unix.stub_set_winsize None;
  let term = ref None in
  ignore (capture_stdout (fun () -> term := Some (N.create_term ())));
  let term = match !term with Some term -> term | None -> assert false in
  Notty_unix.stub_clear_log ();
  let pending_initial = ref false in
  let event_timeout = ref None in
  let event_first = ref None in
  let event_second = ref None in
  let pending_winch = ref false in
  let event_resize = ref None in
  let size_winsize = ref (0, 0) in
  let pending_winsize = ref false in
  let resize_winsize = ref None in
  let size_term = ref (0, 0) in
  let written = capture_stdout (fun () ->
      let reader = N.create_input_reader term in
      pending_initial := N.reader_pending reader;
      event_timeout := N.reader_event ~timeout:0.05 reader term;
      event_first := N.reader_event ~timeout:5.0 reader term;
      event_second := N.reader_event ~timeout:5.0 reader term;
      Notty_unix.stub_fire_winch (100, 40);
      pending_winch := N.reader_pending reader;
      event_resize := N.reader_event ~timeout:0.05 reader term;
      Notty_unix.stub_set_winsize (Some (90, 30));
      size_winsize := N.current_size term;
      pending_winsize := N.reader_pending reader;
      resize_winsize := N.take_resize reader term;
      Notty_unix.stub_set_winsize None;
      size_term := N.current_size term;
      N.release_input_reader reader;
      N.release_term term)
  in
  out_bool "reader_pending_initial" !pending_initial;
  out_opt "reader_event_timeout"
    (Option.map event_string !event_timeout);
  out_event_opt "reader_event_first" !event_first;
  out_event_opt "reader_event_second" !event_second;
  out_bool "reader_pending_winch" !pending_winch;
  out_event_opt "reader_event_resize" !event_resize;
  out_raw "current_size_winsize"
    (let w, h = !size_winsize in Printf.sprintf "%dx%d" w h);
  out_bool "reader_pending_winsize" !pending_winsize;
  out_event_opt "take_resize_winsize" !resize_winsize;
  out_raw "current_size_term"
    (let w, h = !size_term in Printf.sprintf "%dx%d" w h);
  out "reader_stdout" written;
  out_raw "reader_term_log"
    (String.concat "|" (Notty_unix.stub_log ()));
  (* winch failure path *)
  Notty_unix.stub_set_winch_fail true;
  Notty_unix.stub_clear_log ();
  let written2 = capture_stdout (fun () ->
      let reader = N.create_input_reader term in
      N.release_input_reader reader)
  in
  out "reader_stdout_winch_fail" written2;
  out_raw "reader_term_log_winch_fail"
    (String.concat "|" (Notty_unix.stub_log ()))

let run_lines_mode () =
  clear_env ();
  let session = Session.make [] in
  let submits = ref [] in
  let code =
    N.run ~on_submit:(fun text -> submits := text :: !submits) session
  in
  out_int "runlines_code" code;
  out_raw "runlines_submits"
    (String.concat "|" (List.map esc (List.rev !submits)));
  out_raw "runlines_session"
    (String.concat "|"
       (List.map (fun m -> esc (Message.text_of m))
          (Session.history session)))

let mode_pty () =
  clear_env ();
  clear_restore_log ();
  Notty_unix.stub_set_size (40, 12);
  Notty_unix.stub_set_winsize None;
  Notty_unix.stub_set_event_fail_at (-1);
  Notty_unix.stub_set_events
    [
      `Key (`ASCII 'h', []);
      `Key (`ASCII 'i', []);
      `Key (`ASCII 'M', [ `Ctrl ]);
      `Key (`ASCII 'X', [ `Ctrl ]);
      `Key (`ASCII 'n', []);
      `Key (`ASCII 'P', [ `Ctrl ]);
      `Key (`Escape, []);
      `Key (`ASCII 'C', [ `Ctrl ]);
    ];
  Notty_unix.stub_clear_log ();
  let tc_before = Unix.tcgetattr Unix.stdin in
  out_raw "pty_tc_before"
    (Printf.sprintf "icrnl=%b inlcr=%b igncr=%b" tc_before.c_icrnl
       tc_before.c_inlcr tc_before.c_igncr);
  let session = Session.make [] in
  let submits = ref [] in
  let commands = ref [] in
  let code = ref (-1) in
  let written =
    capture_stdout (fun () ->
        code :=
          N.run ~directory:"/tmp/tn_home/proj"
            ~on_command:(fun command ->
              commands := command :: !commands;
              true)
            ~on_submit:(fun text -> submits := text :: !submits)
            session)
  in
  out_int "pty_run_code" !code;
  out_raw "pty_submits"
    (String.concat "|" (List.map esc (List.rev !submits)));
  out_raw "pty_commands"
    (String.concat "|" (List.map esc (List.rev !commands)));
  out_int "pty_session_count" (Session.count session);
  out_raw "pty_term_log"
    (String.concat "|" (Notty_unix.stub_log ()));
  out "pty_stdout" written;
  out "pty_restore_log" (read_restore_log ());
  let tc_after = Unix.tcgetattr Unix.stdin in
  out_raw "pty_tc_after"
    (Printf.sprintf "icrnl=%b inlcr=%b igncr=%b" tc_after.c_icrnl
       tc_after.c_inlcr tc_after.c_igncr);
  (* run loop exception: cleanup then re-raise *)
  Notty_unix.stub_set_events [ `Key (`ASCII 'a', []) ];
  Notty_unix.stub_set_event_fail_at 1;
  Notty_unix.stub_clear_log ();
  let raised = ref false in
  let written2 =
    capture_stdout (fun () ->
        try
          ignore
            (N.run ~directory:"/tmp/tn_home/proj" (Session.make []))
        with Failure _ -> raised := true)
  in
  out_bool "pty_run_raised" !raised;
  out_raw "pty_term_log_raised"
    (String.concat "|" (Notty_unix.stub_log ()));
  out "pty_stdout_raised" written2;
  (* on_command returning false stops the loop *)
  Notty_unix.stub_set_event_fail_at (-1);
  Notty_unix.stub_set_events
    [
      `Key (`ASCII 'X', [ `Ctrl ]);
      `Key (`ASCII 'n', []);
      `Key (`ASCII 'a', []);
    ];
  Notty_unix.stub_clear_log ();
  let code3 = ref (-1) in
  let written3 =
    capture_stdout (fun () ->
        code3 :=
          N.run ~directory:"/tmp/tn_home/proj"
            ~on_command:(fun _ -> false)
            (Session.make []))
  in
  out_int "pty_run_command_false_code" !code3;
  out_raw "pty_term_log_command_false"
    (String.concat "|" (Notty_unix.stub_log ()));
  out "pty_stdout_command_false" written3

let mode_atexit () =
  clear_env ();
  clear_restore_log ();
  print_string "atexit-start\n";
  flush stdout;
  let _term = N.create_term () in
  ()

let mode_restorefail () =
  clear_env ();
  clear_restore_log ();
  N.install_term_restore ();
  out "restorefail_log_install" (read_restore_log ());
  let active_created = ref false in
  let written =
    capture_stdout (fun () ->
        let term = N.create_term () in
        active_created := !N.term_active;
        N.release_term term)
  in
  out_bool "restorefail_active" !active_created;
  out "restorefail_stdout" written;
  out_bool "restorefail_active_after" !N.term_active;
  out "restorefail_log" (read_restore_log ());
  out_raw "restorefail_term_log"
    (String.concat "|" (Notty_unix.stub_log ()))

let () =
  match Sys.argv with
  | [| _; "reader" |] -> mode_reader ()
  | [| _; "runlines" |] -> run_lines_mode ()
  | [| _; "pty" |] -> mode_pty ()
  | [| _; "atexit" |] -> mode_atexit ()
  | [| _; "restorefail" |] -> mode_restorefail ()
  | _ -> mode_main ()
