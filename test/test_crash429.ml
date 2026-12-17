open Ocaml_opencode_lib

(* 429 free-limit crash regression: List.nth_opt raises
   Invalid_argument "List.nth" on a negative index (it only
   returns None past the end). The tab-strip mouse handler used
   index = -1 for any mouse event below row 0, so moving the
   mouse in the TUI (e.g. to dismiss the free-limit upsell
   after a 429, or at startup under WSL) crashed with
   Error: List.nth at step_term_event. *)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub haystack i m = needle || go (i + 1))
  in
  m = 0 || go 0

let () =
  let session = Session.create_new ~title:"Crash429" () in
  Session.add_user session "hi";
  let tui =
    Tui.create ~model:"muse-ember-1.1-free" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  assert (Tui_app.layout state).tabs_horizontal;

  (* mouse anywhere below the tab strip: no crash, Continue *)
  let mouse state kind x y =
    let state, action =
      Tui_app.step_term_event state (`Mouse (kind, (x, y), []))
    in
    assert (action = Tui_app.Continue);
    state
  in
  let state = mouse state `Drag 10 5 in
  let state = mouse state (`Press `Left) 10 10 in
  let state = mouse state `Release 10 10 in
  let state = mouse state `Drag 0 39 in
  let state = mouse state (`Press (`Scroll `Down)) 60 20 in
  let state = mouse state (`Press (`Scroll `Up)) 60 20 in

  (* 429 free-limit: upsell opens, shows the original notice,
     mouse + keys navigate, dismiss returns to the prompt and
     mouse below the strip still does not crash *)
  let decision =
    Tui_screens.limit_restore_decision
      ~error_type:"provider.free-limit" ~input_empty:true
      ~mode_normal:true ~dialog_open:false ~now_ms:1_000_000.
      { Tui_screens.last_seen_at = None; dont_show = false }
  in
  assert (decision = Tui_screens.Restore_and_offer);
  let state = Tui_app.open_go_upsell state in
  let text =
    Tui_notty.render_to_string ~width:120 ~height:40
      (Tui_app.image_of_state state)
  in
  assert (contains text "Free limit reached");
  assert (contains text "You've used today's free messages.");
  assert (contains text "subscribe");
  let state = mouse state `Drag 10 5 in
  let state = mouse state `Drag 60 20 in
  (* left/up and right/down cycle the three actions, wrapping *)
  let key state event =
    let state, action = Tui_app.step_term_event state event in
    assert (action = Tui_app.Continue);
    state
  in
  let state = key state (`Key (`Arrow `Left, [])) in
  assert (state.go_selected = "dismiss");
  let state = key state (`Key (`Arrow `Left, [])) in
  assert (state.go_selected = "don't show again");
  let state = key state (`Key (`Arrow `Left, [])) in
  assert (state.go_selected = "subscribe");
  let state = key state (`Key (`Arrow `Right, [])) in
  assert (state.go_selected = "don't show again");
  let state = key state (`Key (`Arrow `Right, [])) in
  assert (state.go_selected = "dismiss");
  (* enter on dismiss closes the panel *)
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  assert (action = Tui_app.Go_upsell_action "dismiss");
  assert (state.panel = None);
  let state = mouse state `Drag 10 5 in
  let _state = mouse state (`Press `Left) 30 15 in

  (* negative-index guards audited alongside *)
  assert (Tui_notty.link_at_lines [ "x" ] ~x:0 ~y:(-1) = None);
  assert (
    Tui_sidebar.step_tabs
      (Tui_sidebar.create_tabs [] "")
      (Tui_sidebar.Leader_digit 0)
    = (Tui_sidebar.create_tabs [] "", Tui_sidebar.No_tab_action));

  (* 429 classification survives the bare-message surfaces so
     the notice/upsell trigger: fail_turn settles an assistant
     error typed provider.free-limit, not unknown *)
  assert (
    (Message.error_of_message
       "Free usage limit reached. Connect a provider or subscribe \
        to OpenCode Go to keep going, or switch models.")
      .type_
    = "provider.free-limit");
  assert ((Message.error_of_message "boom").type_ = "unknown");
  let session2 = Session.create_new ~title:"Crash429b" () in
  let tui2 =
    Tui.create ~model:"muse-ember-1.1-free" ~provider:"opencode"
      ~directory:"/tmp/proj" ~color_enabled:false session2
  in
  let state2 = Tui_app.create ~width:120 ~height:40 tui2 in
  let state2, _ =
    Tui_app.step_term_event state2 (`Key (`ASCII 'h', []))
  in
  let state2, _ =
    Tui_app.step_term_event state2 (`Key (`ASCII 'i', []))
  in
  let state2, action =
    Tui_app.step_term_event state2 (`Key (`ASCII 'M', [ `Ctrl ]))
  in
  let prompt =
    match action with
    | Tui_app.Submit prompt -> prompt
    | _ -> assert false
  in
  let transport _request _emit _ask =
    Error
      "Free usage limit reached. Connect a provider or subscribe \
       to OpenCode Go to keep going, or switch models."
  in
  let state2, result = Tui_app.drive ~transport state2 prompt in
  assert (Result.is_error result);
  (match List.rev (Session.history session2) with
   | Message.Assistant { error = Some e; _ } :: _ ->
       assert (e.type_ = "provider.free-limit")
   | _ -> assert false);
  let text2 =
    Tui_notty.render_to_string ~width:120 ~height:40
      (Tui_app.image_of_state state2)
  in
  assert (contains text2 "You've used today's free messages.");
  (* mouse below the strip after the 429 settle: no crash *)
  let _state2 = mouse state2 `Drag 10 5 in

  print_endline "test_crash429 ok"
