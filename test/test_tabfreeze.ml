open Ocaml_opencode_lib

let assert_ cond msg = if not cond then failwith msg

let model =
  { Message.id = "muse-ember-1.1-free"; providerID = "opencode";
    variant = None }

let big_session title n =
  let session = Session.create_new ~title () in
  for i = 1 to n do
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            (Printf.sprintf
               "## Reply %d in %s\n\n- **%s CLI**: streaming output \
                and `auth/login/mcp` completion, shell analysis.\n\
                - **%s Core**: config discovery, JSONC, SQLite.\n\n\
                %s paragraph with `inline code` and **bold** text \
                wrapping across the terminal width for measurement \
                purposes in this reply number %d of %s.\n"
               i title title title title i title)))
  done;
  session

let () =
  Unix.putenv "TERM" "xterm-256color";
  Unix.putenv "OPENCODE_SYNC_OUTPUT" "";
  let a = big_session "Alpha" 1500 in
  let b = big_session "Beta" 1500 in
  let tui =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~directory:"/tmp/proj" a
  in
  let state = Tui_app.create ~width:200 ~height:50 tui in
  let state =
    {
      state with
      Tui_app.tabs =
        Tui_sidebar.create_tabs
          [
            Tui_sidebar.make_tab ~title:"Alpha" (Session.id a);
            Tui_sidebar.make_tab ~title:"Beta" (Session.id b);
          ]
          (Session.id a);
    }
  in
  let diff = Tui_notty.create_frame_diff () in
  let frame state =
    let t0 = Unix.gettimeofday () in
    let image = Tui_app.image_of_state state in
    let out =
      Tui_notty.diff_frame_output diff ~width:200 ~height:50 image
        ~cursor:(Tui_app.cursor_of_state state)
    in
    ((Unix.gettimeofday () -. t0) *. 1000., String.length out)
  in
  let ms, bytes = frame state in
  Printf.printf "first A frame %.1fms %d bytes\n%!" ms bytes;
  let state_b = Tui_app.switch_session state b in
  let ms, bytes = frame state_b in
  Printf.printf "switch A->B frame %.1fms %d bytes\n%!" ms bytes;
  let state_a = Tui_app.switch_session state_b a in
  let ms, bytes = frame state_a in
  Printf.printf "switch B->A frame %.1fms %d bytes\n%!" ms bytes;
  (* warm switches: cached chunks, only the visible window and
     the strip change; must stay well inside a frame budget *)
  let worst = ref 0. in
  let cur = ref state_a in
  for _ = 1 to 6 do
    cur := Tui_app.switch_session !cur b;
    let ms, bytes = frame !cur in
    worst := max !worst ms;
    Printf.printf "warm switch A->B %.1fms %d bytes\n%!" ms bytes;
    cur := Tui_app.switch_session !cur a;
    let ms, bytes = frame !cur in
    worst := max !worst ms;
    Printf.printf "warm switch B->A %.1fms %d bytes\n%!" ms bytes
  done;
  assert_ (!worst < 100.) "warm tab switch frame under 100ms";
  (* pinning never duplicates: single tab stays one, physically
     identical so tick/refresh identity checks skip repaints *)
  let single = [ Tui_sidebar.make_tab ~title:"Only" "ses_only" ] in
  let pinned = Tui_sidebar.pin_active single "ses_only" in
  assert_ (List.length pinned = 1) "single tab pin keeps one tab";
  assert_ (pinned == single) "single tab pin is identity";
  let dup =
    [
      Tui_sidebar.make_tab ~title:"Only" "ses_only";
      Tui_sidebar.make_tab ~title:"Only" "ses_only";
    ]
  in
  assert_
    (List.length (Tui_sidebar.pin_active dup "ses_only") = 1)
    "pin dedupes stored duplicates";
  (* switching within a one-tab state keeps one tab *)
  let only = big_session "Only" 3 in
  let tui =
    Tui.create ~agent:"build" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" ~directory:"/tmp/proj" only
  in
  let one = Tui_app.create ~width:200 ~height:50 tui in
  let one =
    {
      one with
      Tui_app.tabs =
        Tui_sidebar.create_tabs
          [ Tui_sidebar.make_tab ~title:"Only" (Session.id only) ]
          (Session.id only);
    }
  in
  let one = Tui_app.switch_session one only in
  assert_
    (List.length one.Tui_app.tabs.Tui_sidebar.tabs = 1)
    "one conversation, one tab after switch";
  let one = Tui_app.tick one in
  assert_
    (List.length one.Tui_app.tabs.Tui_sidebar.tabs = 1)
    "one conversation, one tab after tick pin";
  (* hover after a click: pointer rests on the strip. A fitting
     title must not animate -- no 80ms full-frame redraws. *)
  let hovered = { state_a with Tui_app.tab_hovered = Some (Session.id a) } in
  assert_
    (not (Tui_app.animation_active hovered))
    "fitting hovered title is not animation";
  let now = Unix.gettimeofday () in
  let s1 = Tui_app.tick ~now:(now +. 1.) hovered in
  assert_ (s1 == hovered) "hover tick is identity for fitting title";
  let _, bytes = frame hovered in
  let _, bytes2 = frame s1 in
  Printf.printf "hover frame %d then %d bytes\n%!" bytes bytes2;
  assert_ (bytes2 = 0) "unchanged hover frame writes nothing";
  (* an overflowing title still marquees *)
  let long_title =
    "A very long session title that cannot fit in one tab cell at all"
  in
  let state_long =
    {
      state_a with
      Tui_app.tabs =
        Tui_sidebar.create_tabs
          [
            Tui_sidebar.make_tab ~title:"Alpha" (Session.id a);
            Tui_sidebar.make_tab ~title:long_title (Session.id b);
          ]
          (Session.id a);
      tab_hovered = Some (Session.id b);
    }
  in
  assert_
    (Tui_app.animation_active state_long)
    "overflowing hovered title animates";
  let s2 = Tui_app.tick ~now:(now +. 1.) state_long in
  assert_
    (s2.Tui_app.tab_marquee_offset
     = state_long.Tui_app.tab_marquee_offset + 1)
    "marquee advances for overflowing title";
  print_endline "test_tabfreeze ok"
