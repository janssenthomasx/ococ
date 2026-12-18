open Ocaml_opencode_lib

(* User screenshot (home, wide terminal): dark ghost bands trailed
   the logo and prompt rows to the right edge, with horizontal
   lines through the logo. The bands were cells on the terminal
   default background: nested styled segments lost the outer bg
   at the second segment's reset, and row padding after them had
   no bg at all. Also: home FPS read 2.0 (idle poll counted as
   frame rate, marquee stepped at poll cadence) and clicking a
   top tab did not switch sessions (unpersisted draft session
   not found in the store; hit geometry diverged from render
   geometry once tabs overflowed). *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let bg_seq (c : Tui_theme.color) =
  Printf.sprintf "48;2;%d;%d;%d" c.r c.g c.b

let render ~width ~height image =
  Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width ~height image

let () =
  let theme = Tui_theme.default in
  let base = theme.background_base in
  (* one combined SGR sequence per styled segment *)
  let styled =
    Tui_theme.style ~fg:theme.text_base ~bg:base ~bold:true "x"
  in
  assert (contains styled "\027[1;38;2;");
  assert (contains styled ";48;2;");
  (* adjacent nested segments + trailing padding keep the outer
     bg: no default-bg (49) cells anywhere in the row *)
  let line =
    Tui_theme.style ~bg:base
      (Tui_theme.style ~fg:theme.text_base "a"
      ^ Tui_theme.style ~fg:theme.text_muted "b"
      ^ "   pad")
  in
  let ansi =
    render ~width:10 ~height:1
      (Tui_notty.image_of_lines
         ~default_bg:(Tui_notty.notty_color base)
         ~width:10 ~height:1 [ line ])
  in
  assert (contains ansi (bg_seq base));
  assert (not (contains ansi "[49m"));
  assert (not (contains ansi ";49m"));
  (* plain text/padding takes the frame default bg *)
  let ansi =
    render ~width:10 ~height:1
      (Tui_notty.image_of_lines
         ~default_bg:(Tui_notty.notty_color base)
         ~width:10 ~height:1 [ "hi" ])
  in
  assert (contains ansi (bg_seq base));
  assert (not (contains ansi "[49m"));
  (* short/missing rows fill the frame rectangle (no void ghost
     residue from the previous frame) *)
  let image =
    Tui_notty.image_of_lines
      ~default_bg:(Tui_notty.notty_color base)
      ~width:20 ~height:3 [ "hi" ]
  in
  assert (Notty.I.width image = 20);
  assert (Notty.I.height image = 3);
  (* full home frame: no default-bg cells at wide size *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/proj" session
  in
  let tabs =
    Tui_sidebar.create_tabs
      [
        Tui_sidebar.make_tab ~title:"Stored" "ses_stored";
        Tui_sidebar.make_tab ~title:Tui_sidebar.new_session_tab_title
          ~draft:true (Session.id session);
      ]
      (Session.id session)
  in
  let state = Tui_app.create ~width:160 ~height:40 ~tabs tui in
  let ansi = render ~width:160 ~height:40 (Tui_app.image_of_state state) in
  assert (not (contains ansi "[49m"));
  assert (not (contains ansi ";49m"));
  (* tab hit geometry matches render geometry under overflow:
     marker columns hit nothing, first visible cell is hl_start *)
  let many =
    List.init 20 (fun i ->
        Tui_sidebar.make_tab
          ~title:(Printf.sprintf "Tab %d" i)
          (Printf.sprintf "ses_%d" i))
  in
  let tabs = Tui_sidebar.create_tabs many "ses_19" in
  let layout = Tui_sidebar.horizontal_layout ~width:80 tabs in
  assert (layout.hl_start > 0);
  assert (Tui_sidebar.tab_at_horizontal ~width:80 tabs 0 = None);
  (match
     Tui_sidebar.tab_at_horizontal ~width:80 tabs
       (layout.hl_before_width + 1)
   with
  | Some (index, tab, _) ->
      assert (index = layout.hl_start);
      assert (tab.session_id = Printf.sprintf "ses_%d" layout.hl_start)
  | None -> assert false);
  (* clicking the other tab activates it; draft input survives
     switching away and back *)
  let state =
    {
      state with
      Tui_app.input =
        { state.Tui_app.input with Tui_input.text = "draft text" };
    }
  in
  let state, _ =
    Tui_app.step_term_event state (`Mouse (`Press `Left, (5, 0), []))
  in
  let state, action =
    Tui_app.step_term_event state (`Mouse (`Release, (5, 0), []))
  in
  assert (action = Tui_app.Activate_session "ses_stored");
  let stored = Session.create "ses_stored" in
  let state = Tui_app.switch_session state stored in
  assert (state.Tui_app.input.Tui_input.text = "");
  let state = Tui_app.switch_session state session in
  assert (state.Tui_app.input.Tui_input.text = "draft text");
  (* marquee steps at 80ms cadence, not per loop tick; hover
     counts as animation for the idle timeout only while the
     hovered title overflows its cell (a fitting title is
     static and must not keep the loop redrawing) *)
  let state =
    {
      state with
      Tui_app.tabs =
        Tui_sidebar.create_tabs
          [
            Tui_sidebar.make_tab
              ~title:"Stored session with a title too long for its cell"
              "ses_stored";
            Tui_sidebar.make_tab ~title:Tui_sidebar.new_session_tab_title
              ~draft:true (Session.id session);
          ]
          (Session.id session);
      tab_hovered = Some "ses_stored";
    }
  in
  assert (Tui_app.animation_active state);
  let state = Tui_app.tick ~now:1000. state in
  let offset = state.Tui_app.tab_marquee_offset in
  let state = Tui_app.tick ~now:1000.04 state in
  assert (state.Tui_app.tab_marquee_offset = offset);
  let state = Tui_app.tick ~now:1000.09 state in
  assert (state.Tui_app.tab_marquee_offset = offset + 1);
  print_endline "test_ghost ok"
