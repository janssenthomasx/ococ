open Ocaml_opencode_lib

(* 0.1.11 user recheck: ghost lines still jumping and FPS not
   improved on native Ubuntu (GNOME/VTE), while WSL/Windows
   Terminal runs 58.9fps. Root cause: Term.image repaints the
   whole screen every frame and each row starts with erase-to-EOL
   to the terminal default bg; VTE shows those intermediate bands
   and pays full truecolor repaint cost at wide sizes. Fix is a
   row-diff frame in one DEC-2026 synchronized write, no erase.
   Also: the tab strip " + " add button had no hit handling. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let count haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i acc =
    if i + n > h then acc
    else if String.sub haystack i n = needle then go (i + n) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0

let () =
  Unix.putenv "TERM" "xterm-kitty";
  assert (Tui_notty.synchronized_output ());
  Unix.putenv "TERM" "xterm-256color";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "TERM" "dumb";
  assert (not (Tui_notty.synchronized_output ()));
  Unix.putenv "TERM" "xterm-kitty";
  let theme = Tui_theme.default in
  let base = theme.background_base in
  let image lines =
    Tui_notty.image_of_lines
      ~default_bg:(Tui_notty.notty_color base)
      ~width:40 ~height:3 lines
  in
  let diff = Tui_notty.create_frame_diff () in
  let first =
    Tui_notty.diff_frame_output diff ~width:40 ~height:3
      (image [ "hello"; "world" ])
      ~cursor:(Some (2, 0))
  in
  (* synchronized frame, all rows first time, no erase-to-EOL *)
  assert (contains first "\027[?2026h");
  assert (contains first "\027[?2026l");
  assert (not (contains first "\027[K"));
  assert (contains first "hello");
  assert (contains first "\027[1;3H\027[?25h");
  (* unchanged frame emits nothing: idle home costs no repaint *)
  let again =
    Tui_notty.diff_frame_output diff ~width:40 ~height:3
      (image [ "hello"; "world" ])
      ~cursor:(Some (2, 0))
  in
  assert (again = "");
  (* one changed row emits only that row *)
  let changed =
    Tui_notty.diff_frame_output diff ~width:40 ~height:3
      (image [ "hello"; "there" ])
      ~cursor:(Some (2, 0))
  in
  assert (contains changed "there");
  assert (not (contains changed "hello"));
  assert (count changed "\027[?2026h" = 1);
  assert (not (contains changed "\027[K"));
  (* resize forces a full frame *)
  let resized =
    Tui_notty.diff_frame_output diff ~width:20 ~height:2
      (Tui_notty.image_of_lines
         ~default_bg:(Tui_notty.notty_color base)
         ~width:20 ~height:2 [ "hello"; "there" ])
      ~cursor:None
  in
  assert (contains resized "hello" && contains resized "there");
  (* tab strip + button hit geometry + click creates new session *)
  let session = Session.create "ses_a" in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/proj" session
  in
  let tabs =
    Tui_sidebar.create_tabs
      [
        Tui_sidebar.make_tab ~title:"Alpha" "ses_a";
        Tui_sidebar.make_tab ~title:"Beta" "ses_b";
      ]
      "ses_a"
  in
  let layout = Tui_sidebar.horizontal_layout ~width:220 tabs in
  let plus_x = layout.hl_markers + (layout.hl_cell_width * layout.hl_count) in
  assert (Tui_sidebar.add_at_horizontal ~width:220 tabs (plus_x + 1));
  assert (not (Tui_sidebar.add_at_horizontal ~width:220 tabs 1));
  assert (not (Tui_sidebar.add_at_horizontal ~width:220 tabs (plus_x + 5)));
  (* draft tab present: no + button (promoted slot instead) *)
  let draft_tabs =
    Tui_sidebar.create_tabs
      [
        Tui_sidebar.make_tab ~title:"Alpha" "ses_a";
        Tui_sidebar.make_tab ~title:Tui_sidebar.new_session_tab_title
          ~draft:true "ses_draft";
      ]
      "ses_draft"
  in
  assert (not (Tui_sidebar.add_at_horizontal ~width:220 draft_tabs plus_x));
  let state = Tui_app.create ~width:220 ~height:60 ~tabs tui in
  let before = Session.id (Tui_app.tui state).Tui.session in
  let state, _ =
    Tui_app.step_term_event state
      (`Mouse (`Press `Left, (plus_x + 1, 0), []))
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Release, (plus_x + 1, 0), []))
  in
  let after = Session.id (Tui_app.tui state).Tui.session in
  assert (after <> before);
  print_endline "test_ghost2 ok"
