open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let () =
  (* web terminals (xterm-256color) must not get DEC 2026 sync:
     partial implementations buffer the frame into a black screen *)
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "";
  Unix.putenv "TERM" "xterm-256color";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "TERM" "screen-256color";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "TERM" "xterm-kitty";
  assert (Tui_notty.synchronized_output ());
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "1";
  Unix.putenv "TERM" "xterm-256color";
  assert (Tui_notty.synchronized_output ());
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "0";
  Unix.putenv "TERM" "xterm-kitty";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "";
  Unix.putenv "TERM" "xterm-256color";
  Unix.putenv "COLORTERM" "truecolor";
  (* SGR dedup: repeated identical styles collapse, text intact *)
  let deduped =
    Tui_notty.dedup_sgr
      "\027[0;38;2;1;2;3mhello\027[0;38;2;1;2;3m world\027[1;1H\027[0;38;2;1;2;3m!\027[0m"
  in
  assert (deduped = "\027[0;38;2;1;2;3mhello world\027[1;1H!\027[0m");
  Unix.putenv "COLORTERM" "";
  assert (Tui_notty.quantize_sgr "\027[0;38;2;128;128;128;48;2;8;8;8m"
          = "\027[0;38;5;244;48;5;16m");
  (* full frame on xterm carries no sync wrapper *)
  let theme = Tui_theme.default in
  let image =
    Tui_notty.image_of_lines
      ~default_bg:(Tui_notty.notty_color theme.background_base)
      ~width:80 ~height:5 [ "hello"; "world" ]
  in
  let diff = Tui_notty.create_frame_diff () in
  let frame =
    Tui_notty.diff_frame_output diff ~width:80 ~height:5 image
      ~cursor:(Some (0, 0))
  in
  assert (not (contains frame "\027[?2026"));
  assert (contains frame "hello");
  print_endline "test_tabslow ok"
