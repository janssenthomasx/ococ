open Ocaml_opencode_lib

let clear_env () =
  List.iter
    (fun name -> Unix.putenv name "")
    [
      "OPENCODE_SYNC_OUTPUT";
      "SSH_CONNECTION";
      "SSH_CLIENT";
      "SSH_TTY";
      "MOSH_CONNECTION";
      "TMUX";
      "STY";
      "ZELLIJ";
      "KITTY_WINDOW_ID";
      "WEZTERM_PANE";
      "GHOSTTY_RESOURCES_DIR";
      "WT_SESSION";
      "TERM_PROGRAM";
      "COLORTERM";
      "OPENTUI_FORCE_TRUECOLOR";
      "ALACRITTY_WINDOW_ID";
      "ALACRITTY_SOCKET";
    ]

let () =
  clear_env ();
  (* before any answer: only known sync terminals are wrapped *)
  Unix.putenv "TERM" "xterm-256color";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "TERM" "xterm-kitty";
  assert (Tui_notty.synchronized_output ());
  (* alacritty has no mode 2026: not wrapped, but truecolor *)
  Unix.putenv "TERM" "alacritty";
  assert (not (Tui_notty.synchronized_output ()));
  assert (Tui_notty.truecolor_terminal ());
  (* multiplexer: never wrapped, its answer is not the client's *)
  Unix.putenv "TERM" "xterm-kitty";
  Unix.putenv "TMUX" "/tmp/tmux,1,1";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "TMUX" "";
  (* truecolor heuristics: screen stays 256, force overrides *)
  Unix.putenv "TERM" "screen-256color";
  Unix.putenv "COLORTERM" "truecolor";
  assert (not (Tui_notty.truecolor_terminal ()));
  Unix.putenv "OPENTUI_FORCE_TRUECOLOR" "1";
  assert (Tui_notty.truecolor_terminal ());
  Unix.putenv "OPENTUI_FORCE_TRUECOLOR" "";
  Unix.putenv "COLORTERM" "";
  (* remote: TERM_PROGRAM does not describe the far endpoint *)
  Unix.putenv "TERM" "xterm-256color";
  Unix.putenv "TERM_PROGRAM" "iTerm.app";
  assert (Tui_notty.truecolor_terminal ());
  Unix.putenv "SSH_CONNECTION" "1.2.3.4 1 5.6.7.8 22";
  assert (not (Tui_notty.truecolor_terminal ()));
  Unix.putenv "SSH_CONNECTION" "";
  Unix.putenv "TERM_PROGRAM" "";
  (* capability replies through the input decoder *)
  let decoder = Tui_notty.create_input_decoder () in
  Unix.putenv "TERM" "xterm-kitty";
  assert (Tui_notty.synchronized_output ());
  (* DA1 answer without a 2026 report: wrapper removed, and the
     reply is consumed, not delivered as keys *)
  Tui_notty.decoder_feed decoder "\027[?62;c";
  assert (Tui_notty.decoder_next decoder = None);
  assert (not (Tui_notty.synchronized_output ()));
  (* DECRPM reporting mode 2026 recognized: wrapper back on,
     even on a plain xterm TERM (remote auto policy) *)
  Unix.putenv "TERM" "xterm-256color";
  Unix.putenv "SSH_CONNECTION" "1.2.3.4 1 5.6.7.8 22";
  Tui_notty.decoder_feed decoder "\027[?2026;2$y";
  assert (Tui_notty.decoder_next decoder = None);
  assert (Tui_notty.synchronized_output ());
  (* DECRPM 0 = not recognized *)
  Tui_notty.decoder_feed decoder "\027[?2026;0$y";
  assert (not (Tui_notty.synchronized_output ()));
  (* explicit override wins over everything *)
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "1";
  assert (Tui_notty.synchronized_output ());
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "0";
  Tui_notty.decoder_feed decoder "\027[?2026;1$y";
  assert (not (Tui_notty.synchronized_output ()));
  print_endline "test_par9 ok"
