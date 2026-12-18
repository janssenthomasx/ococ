open Ocaml_opencode_lib

(* Copy in Google Cloud Shell (user, 0.1.24: copy glyph click and
   drag-select both dead). Cloud Shell runs inside tmux with
   stock defaults: allow-passthrough off drops the DCS-wrapped
   OSC 52 the old code sent exclusively, raw OSC 52 forwarding
   needs set-clipboard + outer Ms (absent in xterm-256color
   terminfo), and xclip has no DISPLAY. The route that reaches
   the browser clipboard under stock tmux is tmux itself:
   load-buffer -w makes the server emit OSC 52 to the client.
   Copy must try every route: raw OSC 52, DCS passthrough,
   tmux load-buffer -w, then host tools that can actually work. *)
let () =
  let emitted = ref [] in
  let ran = ref [] in
  let emit text = emitted := text :: !emitted in
  let env_of pairs name = List.assoc_opt name pairs in
  let reset () =
    emitted := [];
    ran := []
  in
  (* Cloud Shell shape: TMUX + CLOUD_SHELL, no DISPLAY, xclip
     present but failing, tmux present. *)
  reset ();
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun command text ->
        ran := (command, text) :: !ran;
        command = "tmux load-buffer -w -")
      ~env:
        (env_of
           [ ("TMUX", "/tmp/tmux-1000/default,1,0");
             ("CLOUD_SHELL", "true") ])
      ~exists:(fun _ -> true) "hello copy"
  in
  assert ok;
  (* raw + DCS in one emit *)
  assert (
    !emitted
    = [ Tui_effects.osc52 "hello copy"
        ^ "\027Ptmux;\027"
        ^ Tui_effects.osc52 "hello copy"
        ^ "\027\\" ]);
  (* tmux route ran with the plain text; xclip/wl-copy/xsel were
     skipped without DISPLAY/WAYLAND_DISPLAY *)
  assert (List.mem ("tmux load-buffer -w -", "hello copy") !ran);
  assert (
    not
      (List.exists
         (fun (command, _) ->
           command = "xclip -selection clipboard"
           || command = "wl-copy"
           || command = "xsel --clipboard --input")
         !ran));
  (* Remote SSH inside tmux: host tools skipped, but the tmux
     terminal route still runs. *)
  reset ();
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun command text ->
        ran := (command, text) :: !ran;
        true)
      ~env:
        (env_of
           [ ("TMUX", "/tmp/tmux-1000/default,1,0");
             ("SSH_TTY", "/dev/pts/0") ])
      ~exists:(fun _ -> true) "remote"
  in
  assert ok;
  assert (!ran = [ ("tmux load-buffer -w -", "remote") ]);
  (* GNU screen: raw + DCS, no tmux route. *)
  reset ();
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun command text ->
        ran := (command, text) :: !ran;
        true)
      ~env:(env_of [ ("STY", "1234.pts-0.host") ])
      ~exists:(fun _ -> false) "hi"
  in
  assert ok;
  assert (
    !emitted
    = [ "\027]52;c;aGk=\007\027P\027]52;c;aGk=\007\027\\" ]);
  assert (!ran = []);
  (* No multiplexer: single raw OSC 52, unchanged. *)
  reset ();
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun _ _ -> true)
      ~env:(env_of []) ~exists:(fun _ -> false) "hi"
  in
  assert ok;
  assert (!emitted = [ "\027]52;c;aGk=\007" ]);
  (* Host candidates: a failing first tool no longer shadows a
     working later one; DISPLAY gates xclip in. *)
  reset ();
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun command text ->
        ran := (command, text) :: !ran;
        command = "xclip -selection clipboard")
      ~env:(env_of [ ("DISPLAY", ":0") ])
      ~exists:(fun _ -> true) "host"
  in
  assert ok;
  assert (
    List.rev !ran
    = [ ("pbcopy", "host"); ("xclip -selection clipboard", "host") ]);
  (* Wayland: wl-copy only with WAYLAND_DISPLAY. *)
  reset ();
  let ok =
    Tui_effects.copy_to_clipboard ~emit
      ~run:(fun command text ->
        ran := (command, text) :: !ran;
        command = "wl-copy")
      ~env:(env_of [ ("WAYLAND_DISPLAY", "wayland-1") ])
      ~exists:(fun command -> command = "wl-copy") "wayland"
  in
  assert ok;
  assert (!ran = [ ("wl-copy", "wayland") ]);
  print_endline "test_copyfix ok"
