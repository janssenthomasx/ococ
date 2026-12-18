open Ocaml_opencode_lib

let assert_ cond msg = if not cond then failwith msg

let () =
  (* decoder: button-35 motion is Hover, coalesced to latest *)
  let decoder = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed decoder
    "\027[<35;10;5M\027[<35;20;6M\027[<35;30;7M";
  (match Tui_notty.decoder_next decoder with
   | Some (`Hover (29, 6)) -> ()
   | _ -> failwith "hover coalesced to latest");
  assert_ (Tui_notty.decoder_next decoder = None) "one hover event";
  (* app: click tab, release, then hover across transcript must
     not auto-select (stale press anchor + Drag conflation) *)
  let session = Session.create_new ~title:"Alpha" () in
  Session.add_user session "hello world this is a long line of text";
  let tui =
    Tui.create ~model:"m" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let app = Tui_app.create ~width:160 ~height:40 tui in
  let sid = Session.id session in
  let app =
    {
      app with
      Tui_app.tabs =
        Tui_sidebar.create_tabs ~color_enabled:false
          [
            Tui_sidebar.make_tab ~title:"Alpha" sid;
            Tui_sidebar.make_tab ~title:"Alpha" sid;
            Tui_sidebar.make_tab ~title:"Beta" "ses_beta";
            Tui_sidebar.make_tab ~title:"Beta" "ses_beta";
          ]
          sid;
    }
  in
  assert_
    (List.length app.Tui_app.tabs.Tui_sidebar.tabs = 2)
    "create_tabs dedupes by session id";
  let mouse kind x y = `Mouse (kind, (x, y), []) in
  let app, _ = Tui_app.step_term_event app (mouse (`Press `Left) 40 0) in
  let app, _ = Tui_app.step_term_event app (mouse `Release 40 0) in
  assert_ (app.Tui_app.mouse_press = None) "press cleared on release";
  let app2, action = Tui_app.step_term_event app (`Hover (80, 20)) in
  assert_ (action = Tui_app.Continue) "hover continues";
  assert_ (app2.Tui_app.text_selection = None) "hover does not select";
  assert_ (not app2.Tui_app.text_selecting) "hover not selecting";
  (* hover with no visible change returns same state physically *)
  let app3, _ = Tui_app.step_term_event app2 (`Hover (90, 25)) in
  assert_ (app3 == app2) "unchanged hover is identity (no repaint)";
  (* stale drag state is cleared by hover, not acted on *)
  let stale =
    {
      app with
      Tui_app.mouse_press = Some (10, 10);
      text_selecting = true;
      tab_dragging = Some "ses_beta";
    }
  in
  let app4, _ = Tui_app.step_term_event stale (`Hover (80, 20)) in
  assert_ (app4.Tui_app.text_selection = None) "stale anchor no select";
  assert_ (app4.Tui_app.mouse_press = None) "stale press cleared";
  assert_ (app4.Tui_app.tab_dragging = None) "stale tab drag cleared";
  (* real drag still selects *)
  let app, _ = Tui_app.step_term_event app (mouse (`Press `Left) 10 5) in
  let app, _ = Tui_app.step_term_event app (mouse `Drag 60 15) in
  assert_ (app.Tui_app.text_selection <> None) "real drag selects";
  (* switch_session clears selection/button state *)
  let other = Session.create_new ~title:"Beta" () in
  let switched = Tui_app.switch_session app other in
  assert_ (switched.Tui_app.text_selection = None) "switch clears selection";
  assert_ (switched.Tui_app.mouse_press = None) "switch clears press";
  assert_ (not switched.Tui_app.text_selecting) "switch clears selecting";
  (* pin/rotate never duplicate *)
  let tabs =
    [
      Tui_sidebar.make_tab ~title:"A" "ses_a";
      Tui_sidebar.make_tab ~title:"A" "ses_a";
      Tui_sidebar.make_tab ~title:"B" "ses_b";
    ]
  in
  assert_
    (List.length (Tui_sidebar.pin_active tabs "ses_a") = 2)
    "pin dedupes";
  assert_
    (List.length (Tui_sidebar.rotate_to_front tabs "ses_b") = 2)
    "rotate dedupes";
  print_endline "test_flicker ok"
