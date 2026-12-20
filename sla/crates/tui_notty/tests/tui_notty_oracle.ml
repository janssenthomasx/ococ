(* Differential oracle for tui_notty: runs the real
   lib/tui_notty.ml + lib/tui_util.ml against scripted Notty /
   Notty_unix / Tui / Tui_dialog / Session stubs and the C
   term-restore stubs. Reports go to TN_REPORT; fd 1 is the
   captured terminal stdout; stdin is a pipe (pty for termios
   cases). The SLA harness mirrors every case. *)
module N = Tui_notty

let report_path = Sys.getenv "TN_REPORT"
let capture_path = Sys.getenv "TN_CAPTURE"
let clog_path = Sys.getenv "TN_CLOG"
let report = open_out report_path

let capture_fd =
  Unix.openfile capture_path [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_TRUNC ] 0o644

let capture_read_fd = Unix.openfile capture_path [ Unix.O_RDONLY ] 0

let () = Unix.dup2 capture_fd Unix.stdout

let stdin_rd, stdin_wr = Unix.pipe ()
let () = Unix.dup2 stdin_rd Unix.stdin
let stdin_wr_open = ref true
let pty_master = ref None
let pty_slave = ref None

let p line =
  output_string report line;
  output_char report '\n'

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

let pr label value = p (label ^ "=" ^ value)
let pe label value = pr label (esc value)
let pi label value = pr label (string_of_int value)
let pb label value = pr label (string_of_bool value)

let submit_log = ref []
let command_log = ref []
let command_script = ref []

let on_submit text = submit_log := !submit_log @ [ text ]

let on_command command =
  command_log := !command_log @ [ command ];
  match !command_script with
  | answer :: rest ->
      command_script := rest;
      answer
  | [] -> true

let clog_seen = ref 0

let read_clog () =
  let lines =
    try
      let ic = open_in clog_path in
      let rec go acc =
        match input_line ic with
        | line -> go (line :: acc)
        | exception End_of_file ->
            close_in ic;
            List.rev acc
      in
      go []
    with _ -> []
  in
  let fresh =
    List.filteri (fun i _ -> i >= !clog_seen) lines
  in
  clog_seen := List.length lines;
  fresh

let capture_seen = ref 0

let read_capture () =
  let size = (Unix.fstat capture_read_fd).Unix.st_size in
  let available = size - !capture_seen in
  if available <= 0 then ""
  else begin
    ignore (Unix.lseek capture_read_fd !capture_seen Unix.SEEK_SET);
    let buf = Bytes.create available in
    let rec fill offset =
      if offset < available then begin
        let read = Unix.read capture_read_fd buf offset (available - offset) in
        if read > 0 then fill (offset + read)
      end
    in
    fill 0;
    capture_seen := size;
    Bytes.to_string buf
  end

let () =
  if Array.exists (fun a -> a = "atexit") Sys.argv then begin
    ignore (N.create_term ());
    exit 0
  end

let checkpoint label =
  let dump name entries =
    pi (label ^ "." ^ name ^ "count") (List.length entries);
    List.iteri (fun i entry -> pe (label ^ "." ^ name ^ string_of_int i) entry) entries
  in
  dump "term" (Notty_unix.take_log ());
  dump "tui" (Tui.take_log ());
  dump "dialog" (Tui_dialog.take_log ());
  dump "session" (Session.take_log ());
  dump "clog" (read_clog ());
  dump "submit" !submit_log;
  submit_log := [];
  dump "command" !command_log;
  command_log := [];
  pe (label ^ ".out") (read_capture ())

let set_env name value = Unix.putenv name value

let env_names =
  [
    "TERM"; "SSH_CONNECTION"; "SSH_CLIENT"; "SSH_TTY"; "MOSH_CONNECTION";
    "TMUX"; "STY"; "ZELLIJ"; "OPENCODE_SYNC_OUTPUT";
    "OPENTUI_FORCE_TRUECOLOR"; "COLORTERM"; "KITTY_WINDOW_ID";
    "WEZTERM_PANE"; "GHOSTTY_RESOURCES_DIR"; "WT_SESSION"; "TERM_PROGRAM";
    "ALACRITTY_WINDOW_ID"; "ALACRITTY_SOCKET"; "TN_CFAIL";
  ]

let clear_env () = List.iter (fun name -> set_env name "") env_names

let feed_stdin text =
  match !pty_master with
  | Some master ->
      ignore (Unix.write master (Bytes.of_string text) 0 (String.length text))
  | None ->
      ignore
        (Unix.write stdin_wr (Bytes.of_string text) 0 (String.length text))

let use_pipe_stdin () =
  pty_master := None;
  pty_slave := None;
  Unix.dup2 stdin_rd Unix.stdin

external openpty : unit -> Unix.file_descr * Unix.file_descr
  = "ocaml_openpty"

let use_pty_stdin () =
  let master, slave = openpty () in
  pty_master := Some master;
  pty_slave := Some slave;
  Unix.dup2 slave Unix.stdin;
  (master, slave)

let tc_flags label =
  match Unix.tcgetattr Unix.stdin with
  | tc ->
      pb (label ^ ".icrnl") tc.Unix.c_icrnl;
      pb (label ^ ".inlcr") tc.Unix.c_inlcr;
      pb (label ^ ".igncr") tc.Unix.c_igncr
  | exception Unix.Unix_error _ -> pr label "tcget=error"

let show_mods mods =
  String.concat "+"
    (List.map
       (function `Shift -> "shift" | `Meta -> "meta" | `Ctrl -> "ctrl")
       mods)

let show_key = function
  | `ASCII c -> "ascii:" ^ string_of_int (Char.code c)
  | `Uchar u -> "uchar:" ^ string_of_int (Uchar.to_int u)
  | `Enter -> "enter"
  | `Tab -> "tab"
  | `Escape -> "escape"
  | `Backspace -> "backspace"
  | `Insert -> "insert"
  | `Delete -> "delete"
  | `Home -> "home"
  | `End -> "end"
  | `Arrow `Up -> "arrow:up"
  | `Arrow `Down -> "arrow:down"
  | `Arrow `Left -> "arrow:left"
  | `Arrow `Right -> "arrow:right"
  | `Page `Up -> "page:up"
  | `Page `Down -> "page:down"
  | `Function n -> "fn:" ^ string_of_int n

let show_button = function
  | `Left -> "left"
  | `Middle -> "middle"
  | `Right -> "right"
  | `Up -> "up"
  | `Down -> "down"

let show_event (event : N.term_event) =
  match event with
  | `Key (key, mods) -> "key " ^ show_key key ^ " mods:" ^ show_mods mods
  | `Mouse (`Press button, (x, y), mods) ->
      Printf.sprintf "mouse press:%s %d,%d mods:%s" (show_button button) x y
        (show_mods mods)
  | `Mouse (`Release, (x, y), mods) ->
      Printf.sprintf "mouse release %d,%d mods:%s" x y (show_mods mods)
  | `Mouse (`Drag, (x, y), mods) ->
      Printf.sprintf "mouse drag %d,%d mods:%s" x y (show_mods mods)
  | `Paste `Start -> "paste start"
  | `Paste `End -> "paste end"
  | `Resize (w, h) -> Printf.sprintf "resize %dx%d" w h
  | `End -> "end"
  | `Hover (x, y) -> Printf.sprintf "hover %d,%d" x y

let show_sgr state =
  let color = function
    | None -> "-"
    | Some c ->
        let r, g, b = Notty.A.color_rgb c in
        Printf.sprintf "%d,%d,%d" r g b
  in
  Printf.sprintf "fg=%s bg=%s bold=%b italic=%b underline=%b blink=%b \
                  reverse=%b"
    (color state.N.sgr_fg) (color state.N.sgr_bg) state.N.sgr_bold
    state.N.sgr_italic state.N.sgr_underline state.N.sgr_blink
    state.N.sgr_reverse

let show_tui_key = function
  | None -> "none"
  | Some Tui.Enter -> "enter"
  | Some (Tui.Char text) -> "char:" ^ esc text
  | Some Tui.Backspace -> "backspace"
  | Some Tui.Ctrl_c -> "ctrl_c"
  | Some Tui.Ctrl_d -> "ctrl_d"
  | Some Tui.Ctrl_l -> "ctrl_l"
  | Some Tui.Escape -> "escape"
  | Some Tui.Other -> "other"

let show_dialog_key key = Tui_dialog.show_key key

let show_app_action = function
  | N.Continue -> "continue"
  | N.Exit -> "exit"
  | N.Submit text -> "submit:" ^ esc text
  | N.Command command -> "command:" ^ esc command

let show_app app =
  Printf.sprintf "w=%d h=%d dialog=%s leader=%s pasting=%b mouse=%s \
                  tui_id=%d input=%s"
    app.N.width app.N.height
    (match app.N.dialog with
     | None -> "none"
     | Some dialog -> string_of_int dialog.Tui_dialog.id)
    (Tui_dialog.show_leader app.N.leader)
    app.N.pasting
    (match app.N.mouse with
     | None -> "none"
     | Some (x, y) -> Printf.sprintf "%d,%d" x y)
    app.N.tui.Tui.id (esc app.N.tui.Tui.input)

let show_cursor = function
  | None -> "none"
  | Some (x, y) -> Printf.sprintf "%d,%d" x y

let lines_of list = list

let () = clear_env ()

(* ---- G1: SGR parse/apply ---- *)
let () =
  let cases =
    [
      ""; "0"; "1;38;2;255;0;0"; "38:2::10:20:30"; "38:2:10:20:30";
      "48:5:200"; "38:5"; "x"; "1;;3"; "-1"; "38:2:1:2";
      "48:2::1:2:3;7"; " 1"; "1_0"; "0x10"; "999999999999999999999";
      "+5"; "38:9:1"; "38:2:1:2:3:4"; "1_"; "_1"; "0b101"; "010";
      "4611686018427387903"; "4611686018427387904"; "-4611686018427387904";
    ]
  in
  List.iteri
    (fun i raw ->
      pr
        ("g01.p" ^ string_of_int i)
        (String.concat "," (List.map string_of_int (N.parse_sgr_params raw))))
    cases;
  let applies =
    [
      [ 1 ]; [ 38; 2; 300; -5; 12 ]; [ 38; 5; 196 ]; [ 38; 5; 300 ];
      [ 31 ]; [ 91 ]; [ 42 ]; [ 102 ]; [ 0; 1 ]; [ 1; 0 ]; [ 22 ];
      [ 39 ]; [ 49 ]; [ 2; 9 ]; [ 38; 2; 1; 2 ]; [ 38 ]; [ 48; 5 ];
      [ 7; 27 ]; [ 4; 24; 5; 25; 3; 23 ]; [ 107 ]; [ 30; 40; 90; 100 ];
      [ 38; 5; -1 ]; [ 38; 2; 0; 0; 0 ]; [ 1; 3; 4; 5; 7 ];
      [ 48; 2; 9; 8; 7; 39; 49 ];
    ]
  in
  List.iteri
    (fun i params ->
      pr ("g01.a" ^ string_of_int i) (show_sgr (N.sgr_apply N.sgr_empty params)))
    applies;
  let state = N.sgr_apply N.sgr_empty [ 1; 38; 2; 1; 2; 3 ] in
  pr "g01.attr0" (Notty.A.dump_attr (N.attr_of_sgr_state state));
  pr "g01.attr1"
    (Notty.A.dump_attr
       (N.attr_of_sgr_state ~default_bg:(Notty.A.rgb_888 ~r:9 ~g:8 ~b:7) state));
  pr "g01.attr2"
    (Notty.A.dump_attr
       (N.attr_of_sgr_state ~default_bg:(Notty.A.rgb_888 ~r:9 ~g:8 ~b:7)
          N.sgr_empty));
  pr "g01.attr3" (Notty.A.dump_attr (N.attr_of_sgr_state N.sgr_empty))

(* ---- G2: image_of_line / render ---- *)
let () =
  let dump label img = pe label (Notty.I.dump img) in
  let cases =
    [
      ("plain", None, "hello");
      ("styled", None, "\027[1;38;2;255;0;0mred\027[0m plain");
      ( "nested",
        None,
        "\027[48;2;10;20;30mA\027[38;2;1;2;3mB\027[0mC\027[0mD" );
      ("toggle", None, "\027[48;2;10;20;30mA\027[7mB\027[27mC\027[0mD");
      ("toggle2", None, "\027[38;2;200;0;0mA\027[39mB\027[0mC");
      ("unterm", None, "a\027[38;2;1;2");
      ("escatend", None, "ab\027");
      ("emptyparam", None, "a\027[mb");
      ("colon", None, "\027[38:2::10:20:30mX\027[0m");
      ("c256", None, "\027[38;5;196;48;5;240mX\027[0m");
      ("tab", None, "a\tb");
      ("tab7", None, "1234567\tx");
      ("tab8", None, "12345678\tx");
      ("ctrl", None, "a\001b\127c");
      ("c1", None, "a\194\128b");
      ("badutf", None, "a\255b");
      ("trunc", None, "a\228\184");
      ("lonelead", None, "\228");
      ("combining", None, "e\204\129x");
      ("cjk", None, "a\228\184\173b");
      ("zwj", None, "\240\159\145\169\226\128\141\240\159\146\187");
      ("onlyesc", None, "\027[31m\027[0m");
      ("empty", None, "");
      ("bgdef", Some (Notty.A.rgb_888 ~r:5 ~g:6 ~b:7), "ab\027[38;2;1;1;1mc");
      ("sgrbadchan", None, "\027[38;2;999;-3;xX\027[0m");
      ("nested3", None, "\027[48;2;1;1;1m\027[38;2;2;2;2m\027[1mX\027[0mY\027[0mZ\027[0mW");
      ("resetmid", None, "\027[1mA\027[0m\027[3mB\027[0m");
      ("toggle_stack", None, "\027[48;2;9;9;9m\027[7mA\027[0mB\027[27mC");
    ]
  in
  List.iter
    (fun (label, bg, line) ->
      dump ("g02." ^ label) (N.image_of_line ?default_bg:bg line))
    cases;
  let img =
    N.image_of_lines ~width:10 ~height:3 [ "ab"; "\027[31mcd\027[0m"; "" ]
  in
  dump "g02.lines" img;
  pe "g02.render_dumb" (N.render_to_string ~width:10 ~height:3 img);
  pe "g02.render_ansi"
    (N.render_to_string ~cap:Notty.Cap.ansi ~width:10 ~height:3 img);
  pe "g02.render_crop"
    (N.render_to_string ~cap:Notty.Cap.ansi ~width:3 ~height:2 img);
  pe "g02.render_big"
    (N.render_to_string ~cap:Notty.Cap.ansi ~width:12 ~height:5 img);
  let img2 = N.image_of_lines [ "abc"; "d" ] in
  dump "g02.lines_now" img2;
  let img3 = N.image_of_lines ~width:0 ~height:0 [ "abc" ] in
  dump "g02.lines_zero" img3;
  let img4 = N.image_of_lines ~width:(-3) [ "abc" ] in
  dump "g02.lines_negw" img4;
  let img5 =
    N.image_of_lines ~default_bg:(Notty.A.rgb_888 ~r:1 ~g:2 ~b:3) ~width:4
      ~height:2 [ "ab" ]
  in
  dump "g02.lines_bgfill" img5;
  List.iteri
    (fun i row -> pe ("g02.frow" ^ string_of_int i) row)
    (Array.to_list (N.frame_rows ~width:6 ~height:2 img5))

(* ---- G3: sanitize ---- *)
let () =
  let cases =
    [
      (0, "a\tb"); (7, "\tx"); (8, "\tx"); (9, "\tx"); (0, "\t\t");
      (3, "a\001\002b"); (0, "x\194\159y"); (0, "\240\159\152\128z");
      (0, "a\255\254b"); (0, "a\240\159\152"); (5, "ab\t");
      (0, "\226\128\141"); (0, "a\237\160\128b");
    ]
  in
  List.iteri
    (fun i (col, text) ->
      let out, next = N.sanitize_segment ~col text in
      pe ("g03.s" ^ string_of_int i) out;
      pi ("g03.c" ^ string_of_int i) next)
    cases

(* ---- G4: urls ---- *)
let () =
  let texts =
    [
      "see https://example.com/a,b. end";
      "http://x";
      "http:// ";
      "https://";
      "(https://a.b/c)";
      "\"https://a.b/c\"";
      "a http://one.b/1 b https://two.b/2; c";
      "https://a.b/c?d=e;f";
      "https://a.b/c).";
      "no links here";
      "http://a.b";
      "xhttps://a.b/c";
      "https://a.b/\228\184\173";
    ]
  in
  List.iteri
    (fun i text ->
      let ranges = N.url_ranges text in
      pi ("g04.n" ^ string_of_int i) (List.length ranges);
      List.iteri
        (fun j (start, stop, href) ->
          pr
            ("g04.r" ^ string_of_int i ^ "." ^ string_of_int j)
            (Printf.sprintf "%d,%d,%s" start stop (esc href)))
        ranges)
    texts;
  pe "g04.osc8" (N.osc8 ~href:"https://a.b" "text");
  let lines = [ "ab https://a.b/cd ef"; "\228\184\173 https://x.y/z"; "" ] in
  let probes =
    [ (0, 0); (3, 0); (5, 0); (16, 0); (17, 0); (3, 1); (4, 1); (0, 5); (0, -1) ]
  in
  List.iteri
    (fun i (x, y) ->
      pr
        ("g04.link" ^ string_of_int i)
        (match N.link_at_lines lines ~x ~y with
         | None -> "none"
         | Some href -> esc href))
    probes

(* ---- G5: dim ---- *)
let () =
  List.iteri
    (fun i v -> pi ("g05.dc" ^ string_of_int i) (N.dim_channel v))
    [ -5; 0; 100; 255; 300; 1; 254 ];
  let c = N.dim_color { Tui_theme.r = 200; g = 100; b = 50; a = 77 } in
  pr "g05.dcolor" (Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a);
  let lines =
    [
      "\027[38;2;200;100;50mX\027[0m";
      "\027[48;2;255;255;255;38;5;9mY";
      "\027[38:2::10:20:30mZ";
      "plain";
      "\027[38;2;1;2";
      "\027[1;38;2;0;0;0mA\027[48;2;10;10;10mB";
    ]
  in
  List.iteri (fun i line -> pe ("g05.dl" ^ string_of_int i) (N.dim_line line)) lines;
  List.iteri
    (fun i line -> pe ("g05.dls" ^ string_of_int i) line)
    (N.dim_lines lines);
  pe "g05.dimg"
    (Notty.I.dump
       (N.dim_image_of_lines
          ~default_bg:{ Tui_theme.r = 100; g = 100; b = 100; a = 255 }
          ~width:6 ~height:2 lines));
  pe "g05.dimg2"
    (Notty.I.dump (N.dim_image_of_lines ~width:6 ~height:2 lines))

(* ---- G6: caps / env ---- *)
let caps_dump label =
  pb (label ^ ".sync") (N.synchronized_output ());
  pb (label ^ ".truecolor") (N.truecolor_terminal ());
  pb (label ^ ".answered") !N.caps_answered;
  pr (label ^ ".syncrep")
    (match !N.sync_reported with None -> "none" | Some v -> string_of_bool v);
  pb (label ^ ".tcrep") !N.truecolor_reported;
  pr (label ^ ".version")
    (match !N.terminal_version with None -> "none" | Some v -> esc v);
  pr (label ^ ".kittyflags")
    (match !N.kitty_keyboard_flags with
     | None -> "none"
     | Some v -> string_of_int v);
  pb (label ^ ".kittygfx") !N.kitty_graphics_reported;
  pb (label ^ ".focused") !N.terminal_focused;
  pr (label ^ ".scheme")
    (match !N.color_scheme_reported with
     | None -> "none"
     | Some v -> string_of_int v);
  List.iter
    (fun mode ->
      pb (label ^ ".mode" ^ string_of_int mode) (N.caps_mode_supported mode))
    [ 1016; 2027; 2031; 1004; 2004; 2026; 9999 ]

let () =
  let env_cases =
    [
      ("e00", []);
      ("e01", [ ("TERM", "xterm-kitty") ]);
      ("e02", [ ("TERM", "xterm-256color") ]);
      ("e03", [ ("TERM", "screen-256color") ]);
      ("e04", [ ("TERM", "tmux-256color") ]);
      ("e05", [ ("SSH_CONNECTION", "x"); ("TERM", "xterm-kitty") ]);
      ("e06", [ ("COLORTERM", "truecolor") ]);
      ("e07", [ ("COLORTERM", "24bit"); ("SSH_TTY", "x") ]);
      ("e08", [ ("TERM", "screen"); ("COLORTERM", "truecolor") ]);
      ("e09", [ ("TERM", "screen"); ("TMUX", "x"); ("COLORTERM", "truecolor") ]);
      ("e10", [ ("OPENTUI_FORCE_TRUECOLOR", "1"); ("TERM", "screen") ]);
      ("e11", [ ("OPENTUI_FORCE_TRUECOLOR", "true") ]);
      ("e12", [ ("OPENCODE_SYNC_OUTPUT", "1") ]);
      ("e13", [ ("OPENCODE_SYNC_OUTPUT", "0"); ("TERM", "xterm-kitty") ]);
      ("e14", [ ("OPENCODE_SYNC_OUTPUT", "false") ]);
      ("e15", [ ("OPENCODE_SYNC_OUTPUT", "yes"); ("TERM", "wezterm") ]);
      ("e16", [ ("TERM_PROGRAM", "iTerm.app") ]);
      ("e17", [ ("TERM_PROGRAM", "vscode"); ("SSH_CLIENT", "x") ]);
      ("e18", [ ("WT_SESSION", "x") ]);
      ("e19", [ ("TERM", "foot") ]);
      ("e20", [ ("TERM", "alacritty") ]);
      ("e21", [ ("TERM_PROGRAM", "WarpTerminal") ]);
      ("e22", [ ("MOSH_CONNECTION", "x"); ("COLORTERM", "yes") ]);
      ("e23", [ ("ZELLIJ", "x"); ("TERM", "xterm-kitty") ]);
      ("e24", [ ("TERM", "xterm-ghostty") ]);
      ("e25", [ ("GHOSTTY_RESOURCES_DIR", "x") ]);
      ("e26", [ ("ALACRITTY_SOCKET", "x"); ("SSH_TTY", "y") ]);
    ]
  in
  List.iter
    (fun (label, env) ->
      clear_env ();
      List.iter (fun (name, value) -> set_env name value) env;
      caps_dump ("g06." ^ label);
      pb ("g06." ^ label ^ ".remote") (N.remote_session ());
      pb ("g06." ^ label ^ ".mux") (N.multiplexer_session ()))
    env_cases;
  clear_env ();
  pe "g06.caps_query" N.caps_query;
  List.iteri
    (fun i text -> pe ("g06.hex" ^ string_of_int i) (N.hex_decode text))
    [ "524742"; "5"; "zz"; "5g"; ""; "5463"; "0a0B"; "52474" ];
  N.note_caps_mode 2026 1;
  caps_dump "g06.n1";
  N.note_caps_mode 2026 0;
  caps_dump "g06.n2";
  N.note_caps_mode 1016 2;
  N.note_caps_mode 2004 0;
  caps_dump "g06.n3";
  set_env "TERM" "xterm-kitty";
  caps_dump "g06.n4";
  set_env "OPENCODE_SYNC_OUTPUT" "1";
  caps_dump "g06.n5";
  clear_env ();
  N.note_sync_reported true;
  caps_dump "g06.n6";
  N.note_xtgettcap "1+r524742=31";
  caps_dump "g06.n7";
  N.note_xtgettcap "1+r585858=31;5463=32";
  caps_dump "g06.n8";
  N.note_xtgettcap "0+r524742=31";
  caps_dump "g06.n9";
  N.note_xtgettcap "1+r";
  N.note_xtgettcap "1+rZZ";
  caps_dump "g06.n10";
  N.note_xtversion ">|kitty 0.36";
  caps_dump "g06.n11";
  N.note_xtversion ">|unknownterm 1.0";
  caps_dump "g06.n12";
  N.note_xtversion ">|WezTerm 2024";
  N.note_xtversion "x";
  N.note_xtversion ">|";
  caps_dump "g06.n13";
  pb "g06.focus0" (N.take_focus_repaint ());
  pb "g06.focus1" (N.take_focus_repaint ())

(* ---- G7: quantize / dedup ---- *)
let () =
  List.iteri
    (fun i v -> pi ("g07.qc" ^ string_of_int i) (N.quantize_component v))
    [ 0; 47; 48; 114; 115; 255; -10; 300 ];
  List.iteri
    (fun i (r, g, b) -> pi ("g07.qr" ^ string_of_int i) (N.quantize_rgb r g b))
    [
      (128, 128, 128); (255, 0, 0); (0, 0, 0); (255, 255, 255);
      (8, 8, 8); (9, 9, 9); (247, 247, 247); (248, 248, 248);
      (10, 20, 30); (200, 200, 200);
    ];
  clear_env ();
  set_env "OPENTUI_FORCE_TRUECOLOR" "1";
  pe "g07.qs_tc" (N.quantize_sgr "\027[38;2;128;128;128m");
  clear_env ();
  set_env "TERM" "screen";
  let seqs =
    [
      "\027[38;2;128;128;128m"; "\027[48;2;255;255;255m";
      "\027[1;38;2;10;20;30;48;2;200;200;200m"; "\027[38;2;x;0;0m";
      "\027[m"; "\027[38;5;9m"; "\027[0m"; "\027[38;2;0;0;0m";
      "\027[48;2;8;8;8m";
    ]
  in
  List.iteri (fun i seq -> pe ("g07.qs" ^ string_of_int i) (N.quantize_sgr seq)) seqs;
  let texts =
    [
      "\027[31mA\027[31mB";
      "\027[38;2;128;128;128mA\027[38;2;129;129;129mB";
      "A\027[1mB\027[2;3HC\027[1mD";
      "\027[31m\027[32m\027[31m";
      "abc\027[31";
      "abc\027";
      "\027[?25l\027[?25l";
      "\027[38;2;255;0;0mX\027[38;2;255;0;0mY\027[0mZ\027[0m";
      "";
      "\027[mA\027[mB";
    ]
  in
  List.iteri (fun i text -> pe ("g07.dd" ^ string_of_int i) (N.dedup_sgr text)) texts;
  clear_env ();
  set_env "OPENTUI_FORCE_TRUECOLOR" "1";
  pe "g07.dd_tc" (N.dedup_sgr "\027[38;2;128;128;128mA\027[38;2;129;129;129mB");
  clear_env ()

(* ---- G8: frame diff ---- *)
let () =
  pe "g08.se0" (N.strip_erase "a\027[Kb\027[K");
  pe "g08.se1" (N.strip_erase "\027[K\027[Kx");
  pe "g08.se2" (N.strip_erase "abc\027[");
  let row = "\027[0mab\027[0;38;2;255;0;0mcd\027[0m" in
  List.iteri
    (fun i token ->
      pr
        ("g08.tok" ^ string_of_int i)
        (Printf.sprintf "%s|%d|%b" (esc token.N.text) token.N.cells
           token.N.escape))
    (N.row_tokens row);
  let cells_dump label row width =
    match N.row_cells row width with
    | None -> pr label "none"
    | Some cells ->
        pr label
          (String.concat ";"
             (Array.to_list
                (Array.map
                   (fun cell ->
                     Printf.sprintf "[%s|%s|%b]" (esc cell.N.ctext)
                       (esc cell.N.cstyle) cell.N.cwide)
                   cells)))
  in
  cells_dump "g08.cells0" row 4;
  cells_dump "g08.cells1" row 5;
  cells_dump "g08.cells2" "a\228\184\173b" 4;
  cells_dump "g08.cells3" "e\204\129x" 2;
  cells_dump "g08.cells4" "\204\129x" 2;
  cells_dump "g08.cells5" "\240\159\145\169\226\128\141\240\159\146\187" 4;
  cells_dump "g08.cells6" "" 0;
  cells_dump "g08.cells7" "ab" 0;
  let span_cases =
    [
      ("s0", 4, row, "\027[0mab\027[0;38;2;255;0;0mce\027[0m");
      ("s1", 4, row, row);
      ("s2", 10, "\027[0m0123456789\027[0m", "\027[0m012345678X\027[0m");
      ("s3", 10, "\027[0m0123456789\027[0m", "\027[0mX12345678X\027[0m");
      ("s4", 10, "\027[0m0123456789\027[0m", "\027[0m012X456X89\027[0m");
      ("s5", 10, "\027[0m0123456789\027[0m", "\027[0m012X456789\027[0m");
      ("s6", 4, "a\228\184\173b", "a\228\184\173c");
      ("s7", 4, "a\228\184\173b", "x\228\184\173b");
      ("s8", 4, "ab\228\184\173", "ab\228\184\173");
      ("s9", 6, "\027[0;31mabcdef\027[0m", "\027[0;32mabcdef\027[0m");
      ("s10", 3, "abc", "abcd");
      ("s11", 20, "\027[0m01234567890123456789\027[0m", "\027[0m0123456789012345678X\027[0m");
    ]
  in
  List.iter
    (fun (label, width, prev, next) ->
      pe ("g08." ^ label) (N.row_span_output ~width ~y:2 prev next))
    span_cases;
  clear_env ();
  set_env "OPENCODE_SYNC_OUTPUT" "0";
  let diff = N.create_frame_diff () in
  let img1 = N.image_of_lines ~width:8 ~height:2 [ "hello"; "world" ] in
  pe "g08.f0" (N.diff_frame_output diff ~width:8 ~height:2 img1 ~cursor:None);
  pe "g08.f1" (N.diff_frame_output diff ~width:8 ~height:2 img1 ~cursor:None);
  let img2 = N.image_of_lines ~width:8 ~height:2 [ "hallo"; "world" ] in
  pe "g08.f2" (N.diff_frame_output diff ~width:8 ~height:2 img2 ~cursor:None);
  pe "g08.f3"
    (N.diff_frame_output diff ~width:8 ~height:2 img2 ~cursor:(Some (3, 1)));
  pe "g08.f4"
    (N.diff_frame_output ~cursor_style:5 diff ~width:8 ~height:2 img2
       ~cursor:(Some (3, 1)));
  pe "g08.f5"
    (N.diff_frame_output ~cursor_style:5 diff ~width:8 ~height:2 img2
       ~cursor:(Some (4, 1)));
  pe "g08.f6"
    (N.diff_frame_output diff ~width:8 ~height:2 img2 ~cursor:None);
  N.invalidate_frame diff;
  pe "g08.f7" (N.diff_frame_output diff ~width:8 ~height:2 img2 ~cursor:None);
  let img3 = N.image_of_lines ~width:10 ~height:2 [ "hello"; "world" ] in
  pe "g08.f8" (N.diff_frame_output diff ~width:10 ~height:2 img3 ~cursor:None);
  set_env "OPENCODE_SYNC_OUTPUT" "1";
  N.invalidate_frame diff;
  pe "g08.f9" (N.diff_frame_output diff ~width:10 ~height:2 img3 ~cursor:(Some (0, 0)));
  clear_env ();
  let diff2 = N.create_frame_diff () in
  let wide1 = N.image_of_lines ~width:6 ~height:1 [ "a\228\184\173b" ] in
  pe "g08.w0" (N.diff_frame_output diff2 ~width:6 ~height:1 wide1 ~cursor:None);
  let wide2 = N.image_of_lines ~width:6 ~height:1 [ "a\228\184\173c" ] in
  pe "g08.w1" (N.diff_frame_output diff2 ~width:6 ~height:1 wide2 ~cursor:None);
  let zwj1 =
    N.image_of_lines ~width:8 ~height:1
      [ "\240\159\145\169\226\128\141\240\159\146\187x" ]
  in
  pe "g08.w2" (N.diff_frame_output diff2 ~width:8 ~height:1 zwj1 ~cursor:None);
  let zwj2 =
    N.image_of_lines ~width:8 ~height:1
      [ "\240\159\145\169\226\128\141\240\159\146\187y" ]
  in
  pe "g08.w3" (N.diff_frame_output diff2 ~width:8 ~height:1 zwj2 ~cursor:None)

(* ---- G9: writes + term lifecycle ---- *)
let () =
  N.write_frame "";
  pe "g09.w0" (read_capture ());
  N.write_frame "abc";
  pe "g09.w1" (read_capture ());
  N.write_stdout "xy";
  pe "g09.w2" (read_capture ());
  N.write_stdout_early "z";
  pe "g09.w3" (read_capture ());
  Unix.close Unix.stdout;
  N.write_frame "lost";
  N.write_stdout "lost2";
  Unix.dup2 capture_fd Unix.stdout;
  pe "g09.w4" (read_capture ());
  (* C-fail install must precede the first create_term *)
  set_env "TN_CFAIL" "install";
  let _master, _slave = use_pty_stdin () in
  let term = N.create_term () in
  checkpoint "g09.c1";
  tc_flags "g09.c1tc";
  set_env "TN_CFAIL" "active";
  N.release_term term;
  checkpoint "g09.c2";
  tc_flags "g09.c2tc";
  set_env "TN_CFAIL" "";
  let term2 = N.create_term ~mouse:false () in
  checkpoint "g09.c3";
  tc_flags "g09.c3tc";
  N.resume_term term2;
  checkpoint "g09.c4";
  tc_flags "g09.c4tc";
  N.release_term term2;
  checkpoint "g09.c5";
  tc_flags "g09.c5tc";
  use_pipe_stdin ();
  let term3 = N.create_term () in
  checkpoint "g09.c6";
  N.release_term term3;
  checkpoint "g09.c7";
  let _m2, _s2 = use_pty_stdin () in
  let term4 = N.create_term () in
  checkpoint "g09.c8";
  Unix.close Unix.stdin;
  N.release_term term4;
  checkpoint "g09.c9";
  Unix.dup2 _s2 Unix.stdin;
  tc_flags "g09.c9tc";
  use_pipe_stdin ()

(* ---- G10: key mapping ---- *)
let () =
  let events : Notty.Unescape.event list =
    [
      `Key (`ASCII 'M', [ `Ctrl ]);
      `Key (`ASCII 'm', [ `Ctrl ]);
      `Key (`ASCII 'M', [ `Ctrl; `Shift ]);
      `Key (`Enter, []);
      `Key (`Enter, [ `Shift ]);
      `Key (`ASCII 'C', [ `Ctrl ]);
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
      `Key (`ASCII 'a', []);
      `Key (`ASCII 'A', [ `Shift ]);
      `Key (`ASCII 'a', [ `Ctrl ]);
      `Key (`ASCII 'a', [ `Meta ]);
      `Key (`Uchar (Uchar.of_int 0x4E2D), []);
      `Key (`Uchar (Uchar.of_int 0x4E2D), [ `Ctrl ]);
      `Mouse (`Press `Left, (3, 4), []);
      `Paste `Start;
      `Key (`Function 1, []);
      `Key (`Arrow `Up, []);
      `Key (`Arrow `Down, [ `Ctrl ]);
      `Key (`Page `Down, []);
      `Key (`Home, []);
      `Key (`End, []);
      `Key (`Insert, []);
      `Key (`Delete, []);
      `Key (`ASCII ' ', []);
      `Key (`Uchar (Uchar.of_int 0x1F600), [ `Shift ]);
      `Key (`ASCII '\000', []);
      `Key (`ASCII 'M', [ `Meta; `Ctrl ]);
    ]
  in
  List.iteri
    (fun i event ->
      let label = "g10.k" ^ string_of_int i in
      pr (label ^ ".tui") (show_tui_key (N.tui_key_of_event event));
      pr (label ^ ".dlg") (show_dialog_key (N.dialog_key_of_event event));
      pr (label ^ ".glob") (show_dialog_key (N.global_key_of_event event));
      pb (label ^ ".ret") (N.is_return event);
      pb (label ^ ".nl") (N.is_newline event);
      pb (label ^ ".ctrlc") (N.is_ctrl 'c' event);
      pb (label ^ ".stab") (N.is_shift_tab event);
      pr (label ^ ".text")
        (match N.text_of_event event with
         | None -> "none"
         | Some text -> esc text))
    events;
  List.iteri
    (fun i cp -> pe ("g10.u" ^ string_of_int i) (N.utf8_of_uchar (Uchar.of_int cp)))
    [ 0x24; 0xA2; 0x20AC; 0x1F600; 0x10FFFF; 0x7F; 0x80; 0x800; 0x10000 ]

(* ---- G11: kitty ---- *)
let () =
  List.iteri
    (fun i wire ->
      pr ("g11.m" ^ string_of_int i) (show_mods (N.kitty_mods wire)))
    [ 0; 1; 2; 3; 5; 9; 17; 33; 65; 255; -3; 8; 4 ];
  let show_opt_event = function
    | None -> "none"
    | Some event -> show_event (event :> N.term_event)
  in
  let key_cases =
    [
      (27, 1); (13, 1); (13, 2); (13, 5); (9, 1); (9, 2); (127, 1);
      (57399, 1); (57400, 1); (57408, 1); (57409, 1); (57410, 1);
      (57411, 1); (57412, 1); (57413, 1); (57414, 1); (57414, 5);
      (57415, 1); (57416, 1); (57344, 1); (57345, 1); (57346, 1);
      (57347, 1); (57348, 1); (57349, 1); (57350, 1); (57351, 1);
      (57352, 1); (57353, 1); (57354, 1); (57355, 1); (57356, 1);
      (57357, 1); (57364, 1); (57398, 1); (32, 1); (65, 1); (97, 1);
      (97, 5); (97, 2); (65, 2); (126, 1); (128, 1); (0x4E2D, 1);
      (0x1F600, 1); (0xD800, 1); (0x110000, 1); (31, 1); (0, 1);
      (57363, 1); (57417, 1); (98, 9); (98, 65);
    ]
  in
  List.iteri
    (fun i (cp, wire) ->
      pr ("g11.k" ^ string_of_int i) (show_opt_event (N.kitty_key_event cp wire)))
    key_cases;
  let csi_cases =
    [
      ("97;5", 'u'); ("97;5:3", 'u'); ("97:65;2", 'u'); ("13", 'u');
      ("13;2", 'u'); ("1;5", 'A'); ("1;2:3", 'A'); ("", 'A'); ("1", 'Z');
      ("1;5", 'Z'); ("3;5:2", '~'); ("3", '~'); ("200", '~');
      ("57350;1", 'u'); ("x", 'u'); ("97;0", 'u'); ("97:0;2", 'u');
      ("1;5", 'E'); ("2;1:1", '~'); ("1;5", 'P'); ("5:3", '~');
      ("97;5:2", 'u'); ("97;5:1", 'u'); ("27;5", 'u'); ("9;2", 'u');
      ("1", 'H'); ("2", 'H'); ("1;2", 'F'); ("24;5:3", '~');
      ("11;1:2", '~'); ("97:65:66;2", 'u'); (";5", 'u'); ("97;", 'u');
    ]
  in
  List.iteri
    (fun i (body, final) ->
      pr ("g11.c" ^ string_of_int i) (show_opt_event (N.parse_kitty_csi body final)))
    csi_cases;
  pb "g11.rel0" (N.is_release_sentinel (`Key (`ASCII '\000', [])));
  pb "g11.rel1" (N.is_release_sentinel (`Key (`ASCII '\000', [ `Ctrl ])));
  pb "g11.rel2" (N.is_release_sentinel (`Key (`ASCII 'a', [])));
  pe "g11.push" N.kitty_push;
  pe "g11.pop" N.kitty_pop

(* ---- G12: decoder ---- *)
let drain_decoder label decoder =
  let rec go i =
    match N.decoder_next decoder with
    | Some event ->
        pr (label ^ ".e" ^ string_of_int i) (show_event event);
        go (i + 1)
    | None -> pi (label ^ ".n") i
  in
  go 0;
  pb (label ^ ".pending") (N.decoder_pending decoder)

let () =
  let decoder = N.create_input_decoder () in
  let feed label bytes =
    N.decoder_feed decoder bytes;
    drain_decoder label decoder
  in
  feed "g12.d00" "abc";
  feed "g12.d01" "\r\n\t";
  feed "g12.d02" "\027[A\027[B\027[C\027[D";
  feed "g12.d03" "\027[97;5u";
  feed "g12.d04" "\027[97;5:3u";
  feed "g12.d05" "\027[?2026;1$y";
  caps_dump "g12.d05caps";
  feed "g12.d06" "\027[?2026;0$y\027[?1016;3$y";
  caps_dump "g12.d06caps";
  feed "g12.d07" "\027[?62c";
  feed "g12.d08" "\027[?5u";
  feed "g12.d09" "\027[?997;2n";
  feed "g12.d10" "\027[I";
  pb "g12.d10focus" (N.take_focus_repaint ());
  pb "g12.d10focus2" (N.take_focus_repaint ());
  feed "g12.d11" "\027[O";
  caps_dump "g12.d11caps";
  feed "g12.d12" "\027P1+r524742=31\027\\";
  caps_dump "g12.d12caps";
  feed "g12.d13" "\027P>|ghostty 1.0\027\\";
  caps_dump "g12.d13caps";
  feed "g12.d14" "\027_Gi=31;OK\027\\";
  caps_dump "g12.d14caps";
  feed "g12.d15a" "\027P1+r5463";
  feed "g12.d15b" "=32\027\\x";
  caps_dump "g12.d15caps";
  feed "g12.d16a" "\027[97;5";
  feed "g12.d16b" "u";
  feed "g12.d17" "\027[<0;10;5M";
  feed "g12.d18" "\027[<0;10;5m";
  feed "g12.d19" "\027[<32;3;4M";
  feed "g12.d20" "\027[<35;7;8M\027[<35;9;9M\027[<35;1;2M";
  feed "g12.d21" "\027[<64;1;1M\027[<65;1;1M";
  feed "g12.d22" "\027[<51;2;2M";
  feed "g12.d23" "\027[<x;1;1M";
  feed "g12.d24" "\027\027";
  feed "g12.d25" "\027\027[A";
  feed "g12.d26" "\027a";
  feed "g12.d27a" "\027";
  feed "g12.d27b" "a";
  feed "g12.d28" "\027[200~hello\rworld\027[201~";
  feed "g12.d29a" "\228\184";
  feed "g12.d29b" "\173";
  feed "g12.d30" "\255\254";
  feed "g12.d31" "\027[M !!";
  feed "g12.d32" "\027OP\027O1;5P";
  feed "g12.d33" "a\027[97;5ub";
  feed "g12.d34" "\027[Z\027[1;5Z";
  feed "g12.d35" "\027[1;5A\027[3;5~";
  feed "g12.d36" "\001\003\031\127\008";
  feed "g12.d37" "\027[200~a\027[201~b";
  feed "g12.d38" "\027[?2026;9$y";
  caps_dump "g12.d38caps";
  feed "g12.d39" "\027[?997;x n";
  feed "g12.d40" "\027[?;1$y";
  feed "g12.d41" "\027P0+r524742=31\027\\";
  caps_dump "g12.d41caps";
  feed "g12.d42" "\027[57350u\027[13;2u";
  feed "g12.d43" "x\027[?2026;1$yy";
  feed "g12.d44" "\027[<35;5;5m";
  feed "g12.d45" "\027[<96;3;3M";
  feed "g12.d46" "\027[<2;1;1M\027[<1;1;1M"

(* ---- G13: app / step ---- *)
let () =
  let tui = Tui.make_state ~input:"hi" 42 in
  let app = N.create_app ~width:0 ~height:0 tui in
  pr "g13.a0" (show_app app);
  let app = N.create_app ~width:5000 ~height:2000 tui in
  pr "g13.a1" (show_app app);
  let app = ref (N.create_app ~width:80 ~height:24 tui) in
  let step label event =
    let next, action = N.step_app !app event in
    app := next;
    pr (label ^ ".app") (show_app !app);
    pr (label ^ ".act") (show_app_action action)
  in
  step "g13.s00" (`Resize (0, -5));
  step "g13.s01" (`Resize (100, 30));
  step "g13.s02" (`Mouse (`Press `Left, (5, 6), []));
  step "g13.s03" (`Hover (7, 8));
  step "g13.s04" (`Paste `Start);
  Tui.push_step "hi\n" Tui.Continue;
  step "g13.s05" (`Key (`ASCII 'M', [ `Ctrl ]));
  Tui.push_step "hi\nx" Tui.Continue;
  step "g13.s06" (`Key (`ASCII 'x', []));
  step "g13.s07" (`Key (`ASCII 'C', [ `Ctrl ]));
  step "g13.s08" (`Paste `End);
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Open_palette;
  step "g13.s09" (`Key (`ASCII 'P', [ `Ctrl ]));
  checkpoint "g13.cp0";
  Tui.set_render_lines [ "hello"; "world" ];
  Tui_dialog.set_render_lines [ "palette"; "item" ];
  pr "g13.cursor0" (show_cursor (N.cursor_of_app !app));
  pe "g13.img0" (Notty.I.dump (N.image_of_app !app));
  checkpoint "g13.cp1";
  Tui_dialog.push_step Tui_dialog.Continue;
  step "g13.s10" (`Key (`Arrow `Down, []));
  Tui_dialog.push_step (Tui_dialog.Select "session.new");
  step "g13.s11" (`Key (`ASCII 'M', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Open_palette;
  step "g13.s12" (`Key (`ASCII 'P', [ `Ctrl ]));
  Tui_dialog.push_step Tui_dialog.Close;
  step "g13.s13" (`Key (`Escape, []));
  Tui_dialog.push_global (Tui_dialog.Leader_pending 1.25) Tui_dialog.Leader_armed;
  step "g13.s14" (`Key (`ASCII 'X', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  step "g13.s15" (`Key (`ASCII 'z', []));
  Tui_dialog.push_global (Tui_dialog.Leader_pending 2.5) Tui_dialog.Leader_armed;
  step "g13.s16" (`Key (`ASCII 'X', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle (Tui_dialog.Run_command "app.exit");
  step "g13.s17" (`Key (`ASCII 'q', []));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  step "g13.s18" (`Key (`Tab, [ `Shift ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  Tui.push_step "hi\nxy" (Tui.Submit "hi\nxy");
  step "g13.s19" (`Key (`ASCII 'M', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  Tui.push_step "" Tui.Exit;
  step "g13.s20" (`Key (`ASCII 'C', [ `Ctrl ]));
  step "g13.s21" (`Mouse (`Release, (1, 1), []));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Open_palette;
  step "g13.s22" (`Key (`ASCII 'P', [ `Ctrl ]));
  step "g13.s23" (`Paste `Start);
  Tui_dialog.push_step Tui_dialog.Continue;
  step "g13.s24" (`Key (`Enter, []));
  step "g13.s25" (`Paste `End);
  Tui_dialog.push_step (Tui_dialog.Select "app.exit");
  step "g13.s26" (`Key (`ASCII 'M', [ `Ctrl ]));
  checkpoint "g13.cp2";
  let app2 = N.create_app ~width:40 ~height:10 (Tui.make_state ~input:"ab" 43) in
  pr "g13.cursor1" (show_cursor (N.cursor_of_app app2));
  let app3 =
    N.create_app ~width:44 ~height:10
      (Tui.make_state ~input:"\228\184\173\228\184\173" 44)
  in
  pr "g13.cursor2" (show_cursor (N.cursor_of_app app3));
  let app4 =
    N.create_app ~width:10 ~height:3
      (Tui.make_state ~input:"0123456789abcdef" 45)
  in
  pr "g13.cursor3" (show_cursor (N.cursor_of_app app4));
  let app5 = N.create_app ~width:80 ~height:24 (Tui.make_state ~input:"" 46) in
  pr "g13.cursor4" (show_cursor (N.cursor_of_app app5));
  pe "g13.img1" (Notty.I.dump (N.image_of_app app5));
  checkpoint "g13.cp3";
  let next, action = N.step_app app5 `End in
  pr "g13.end.app" (show_app next);
  pr "g13.end.act" (show_app_action action);
  pr "g13.cmd0" (show_app_action (N.command_action "app.exit"));
  pr "g13.cmd1" (show_app_action (N.command_action "session.new"))

(* ---- G14: run ---- *)
let () = Unix.chdir "/tmp"
let () =
  let session = Session.make 7 in
  feed_stdin "  hello  \n\n   \nworld\t\n";
  Unix.close stdin_wr;
  stdin_wr_open := false;
  let code = N.run ~on_command ~on_submit session in
  pi "g14.r0" code;
  checkpoint "g14.cp0";
  let _m, _s = use_pty_stdin () in
  Notty_unix.Term.set_size (40, 10);
  Tui.set_render_lines [ "line one"; "line two" ];
  Notty_unix.Term.push_event (`Key (`ASCII 'a', []));
  Notty_unix.Term.push_event (`Key (`ASCII 'M', [ `Ctrl ]));
  Notty_unix.Term.push_event (`Key (`ASCII 'P', [ `Ctrl ]));
  Notty_unix.Term.push_event (`Key (`ASCII 'M', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  Tui.push_step "a" Tui.Continue;
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  Tui.push_step "a" (Tui.Submit "a");
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Open_palette;
  Tui_dialog.push_step (Tui_dialog.Select "app.exit");
  let code =
    N.run ~agent:"plan" ~model:"m1" ~provider:"p1" ~variant:"v1"
      ~directory:"/work" ~color_enabled:false ~on_command ~on_submit session
  in
  pi "g14.r1" code;
  checkpoint "g14.cp1";
  Notty_unix.Term.push_event (`Key (`ASCII 'a', []));
  Notty_unix.Term.push_raise "boom";
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  Tui.push_step "a" Tui.Continue;
  let raised =
    try
      ignore (N.run ~on_command ~on_submit session);
      "none"
    with Failure msg -> msg
  in
  pr "g14.raised" raised;
  checkpoint "g14.cp2";
  Notty_unix.Term.push_event (`Key (`ASCII 'P', [ `Ctrl ]));
  Notty_unix.Term.push_event (`Key (`ASCII 'M', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Open_palette;
  Tui_dialog.push_step (Tui_dialog.Select "session.new");
  command_script := [ false ];
  let code = N.run ~on_command ~on_submit session in
  pi "g14.r3" code;
  checkpoint "g14.cp3";
  Unix.chdir "/tmp";
  Notty_unix.Term.push_event (`Key (`ASCII 'C', [ `Ctrl ]));
  Tui_dialog.push_global Tui_dialog.Idle Tui_dialog.Noop;
  Tui.push_step "" Tui.Exit;
  let code = N.run ~on_command ~on_submit session in
  pi "g14.r4" code;
  checkpoint "g14.cp4"

(* ---- G15: reader ---- *)
let () =
  use_pipe_stdin ();
  let stdin_rd2, stdin_wr2 = Unix.pipe () in
  Unix.dup2 stdin_rd2 Unix.stdin;
  let feed2 text =
    ignore (Unix.write stdin_wr2 (Bytes.of_string text) 0 (String.length text))
  in
  let term = N.create_term () in
  Notty_unix.Term.set_size (80, 24);
  Notty_unix.set_winsize None;
  let reader = N.create_input_reader term in
  checkpoint "g15.cp0";
  pb "g15.p0" (N.reader_pending reader);
  feed2 "ab";
  pr "g15.e0"
    (match N.reader_event ~timeout:1.0 reader term with
     | None -> "none"
     | Some event -> show_event event);
  pr "g15.e1"
    (match N.reader_event ~timeout:1.0 reader term with
     | None -> "none"
     | Some event -> show_event event);
  pr "g15.e2"
    (match N.reader_event ~timeout:0.05 reader term with
     | None -> "none"
     | Some event -> show_event event);
  Notty_unix.Term.Winch.fire (100, 30);
  pb "g15.p1" (N.reader_pending reader);
  pr "g15.e3"
    (match N.reader_event ~timeout:1.0 reader term with
     | None -> "none"
     | Some event -> show_event event);
  pr "g15.e4"
    (match N.take_resize reader term with
     | None -> "none"
     | Some event -> show_event event);
  Notty_unix.set_winsize (Some (90, 20));
  pb "g15.p2" (N.reader_pending reader);
  pr "g15.e5"
    (match N.reader_event ~timeout:0.05 reader term with
     | None -> "none"
     | Some event -> show_event event);
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ -> Notty_unix.Term.Winch.fire (110, 40)));
  ignore
    (Unix.setitimer Unix.ITIMER_REAL
       { Unix.it_interval = 0.; Unix.it_value = 0.05 });
  pr "g15.e6"
    (match N.reader_event ~timeout:2.0 reader term with
     | None -> "none"
     | Some event -> show_event event);
  Sys.set_signal Sys.sigalrm Sys.Signal_ignore;
  Notty_unix.set_winsize None;
  feed2 "\027[97;5";
  pr "g15.e7"
    (match N.reader_event ~timeout:0.05 reader term with
     | None -> "none"
     | Some event -> show_event event);
  pb "g15.p3" (N.reader_pending reader);
  feed2 "u";
  pr "g15.e8"
    (match N.reader_event ~timeout:1.0 reader term with
     | None -> "none"
     | Some event -> show_event event);
  N.release_input_reader reader;
  checkpoint "g15.cp1";
  Notty_unix.Term.Winch.set_raise_on_add true;
  let reader2 = N.create_input_reader term in
  checkpoint "g15.cp2";
  Notty_unix.Term.Winch.set_raise_on_add false;
  N.release_input_reader reader2;
  checkpoint "g15.cp3";
  Unix.close stdin_wr2;
  pr "g15.e9"
    (match N.reader_event ~timeout:1.0 reader term with
     | None -> "none"
     | Some event -> show_event event);
  N.release_term term;
  checkpoint "g15.cp4";
  flush report;
  close_out report
