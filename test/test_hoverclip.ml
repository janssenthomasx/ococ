open Ocaml_opencode_lib

let assert_ cond msg = if not cond then failwith msg

let state () =
  let session = Session.create_new ~title:"Hover" () in
  Session.add_user session "question one";
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build"
          ~model:
            { Message.id = "m"; providerID = "test"; variant = None }
          "answer body with enough text to select"));
  let tui =
    Tui.create ~model:"m" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  Tui_app.create ~width:120 ~height:40 tui

let mouse kind x y = `Mouse (kind, (x, y), [])

let clipboard_toast () =
  Tui_screens.toast_make ~variant:Tui_screens.Toast_info
    "Copied to clipboard"

let () =
  (* decoder: a hover stream is Hover events only, coalesced *)
  let decoder = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed decoder
    "\027[<35;20;6M\027[<35;40;8M\027[<35;60;10M";
  (match Tui_notty.decoder_next decoder with
   | Some (`Hover (59, 9)) -> ()
   | _ -> failwith "hover stream coalesced");
  assert_ (Tui_notty.decoder_next decoder = None) "one hover event";
  (* hover across the transcript never copies or toasts *)
  let st = state () in
  let st =
    List.fold_left
      (fun st (x, y) ->
        let st, action = Tui_app.step_term_event st (`Hover (x, y)) in
        assert_ (action = Tui_app.Continue) "hover must not copy";
        st)
      st
      [ (20, 5); (40, 8); (60, 10); (90, 12); (110, 2); (30, 20) ]
  in
  assert_ (not (Tui_app.toast_active st)) "hover must not toast";
  assert_ (st.Tui_app.text_selection = None) "hover must not select";
  (* a Drag/Release stream with no preceding press (release lost
     outside the window, terminal reporting motion as button-held)
     is hover, not a selection copy *)
  let st =
    List.fold_left
      (fun st (x, y) ->
        let st, action =
          Tui_app.step_term_event st (mouse `Drag x y)
        in
        assert_ (action = Tui_app.Continue) "press-less drag must not copy";
        st)
      st
      [ (20, 5); (50, 8); (80, 12) ]
  in
  let st, action = Tui_app.step_term_event st (mouse `Release 80 12) in
  assert_ (action = Tui_app.Continue) "press-less release must not copy";
  assert_ (not (Tui_app.toast_active st)) "press-less release must not toast";
  assert_ (st.Tui_app.text_selection = None) "press-less drag must not select";
  (* stale selection: press+drag, then no-button hover, then a
     stray release at the hover point must not copy *)
  let st = state () in
  let st, _ = Tui_app.step_term_event st (mouse (`Press `Left) 10 5) in
  let st, _ = Tui_app.step_term_event st (mouse `Drag 60 10) in
  assert_ (st.Tui_app.text_selection <> None) "real drag selects";
  let st, action = Tui_app.step_term_event st (`Hover (70, 12)) in
  assert_ (action = Tui_app.Continue) "hover after drag must not copy";
  let st, action = Tui_app.step_term_event st (mouse `Release 70 12) in
  assert_ (action = Tui_app.Continue) "stray release must not copy";
  assert_ (not (Tui_app.toast_active st)) "stray release must not toast";
  (* real drag selection still copies exactly once; further
     press-less motion/release does not re-copy *)
  let st = state () in
  let st, _ = Tui_app.step_term_event st (mouse (`Press `Left) 10 5) in
  let st, _ = Tui_app.step_term_event st (mouse `Drag 60 10) in
  let st, action = Tui_app.step_term_event st (mouse `Release 60 10) in
  (match action with
   | Tui_app.Copy_selection _ -> ()
   | _ -> failwith "real drag release copies");
  assert_ (Tui_app.toast_active st) "copy toast shown";
  let st, action = Tui_app.step_term_event st (mouse `Drag 70 12) in
  assert_ (action = Tui_app.Continue) "motion after copy must not re-copy";
  let st, action = Tui_app.step_term_event st (mouse `Release 70 12) in
  assert_ (action = Tui_app.Continue) "release after copy must not re-copy";
  assert_
    (Tui_screens.toast_pending st.Tui_app.toast_queue = 0)
    "no queued duplicate clipboard toast";
  (* a stray release over a dialog option (no press in the
     dialog) must not select it *)
  let st = state () in
  let st, _ =
    Tui_app.step_term_event st (`Key (`ASCII 'p', [ `Ctrl ]))
  in
  assert_ (st.Tui_app.dialog <> None) "palette open";
  let st, action = Tui_app.step_term_event st (mouse `Release 60 20) in
  assert_ (action = Tui_app.Continue) "stray release must not select dialog";
  assert_ (st.Tui_app.dialog <> None) "dialog survives stray release";
  (* toast hover pause/resume must actually land even when the
     hovered flag is stale: discarding the queue change made the
     toast expire under the pointer and the next queued toast
     flash in its place *)
  let st = state () in
  let t0 = Unix.gettimeofday () in
  let st =
    Tui_app.show_toast ~now:(t0 *. 1000.0) st (clipboard_toast ())
  in
  let theme = (Tui_app.tui st).Tui.theme in
  let tx, ty, tw, th =
    Option.get
      (Tui_pixel.toast_box ~theme ~width:120 st.Tui_app.toast_queue)
  in
  let inside = (tx + (tw / 2), ty + (th / 2)) in
  let stale = { st with Tui_app.toast_hovered = true } in
  let st, _ =
    Tui_app.step_term_event ~now:(t0 +. 1.0) stale
      (`Hover inside)
  in
  assert_ st.Tui_app.toast_queue.Tui_screens.paused
    "hover over toast pauses it";
  let stale =
    {
      st with
      Tui_app.toast_hovered = false;
    }
  in
  let st, _ =
    Tui_app.step_term_event ~now:(t0 +. 2.0) stale (`Hover (20, 20))
  in
  assert_
    (not st.Tui_app.toast_queue.Tui_screens.paused)
    "hover away resumes toast";
  (* identical toasts coalesce: repeated copies while the toast
     is paused must not queue a backlog that flashes one after
     another when the pointer moves away *)
  let queue =
    Tui_screens.toast_show ~now_ms:0.0 Tui_screens.toast_empty
      (clipboard_toast ())
  in
  let queue = Tui_screens.toast_pause ~now_ms:1000.0 queue in
  let queue =
    List.fold_left
      (fun queue i ->
        Tui_screens.toast_show
          ~now_ms:(1000.0 +. float_of_int i)
          queue (clipboard_toast ()))
      queue [ 1; 2; 3; 4; 5 ]
  in
  assert_ (Tui_screens.toast_pending queue = 0)
    "duplicate clipboard toasts do not queue";
  let queue =
    Tui_screens.toast_show ~now_ms:2000.0 queue
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_info "other")
  in
  let queue =
    Tui_screens.toast_show ~now_ms:2100.0 queue
      (Tui_screens.toast_make ~variant:Tui_screens.Toast_info "other")
  in
  assert_ (Tui_screens.toast_pending queue = 1)
    "duplicate queued toast does not queue twice";
  print_endline "test_hoverclip ok"
