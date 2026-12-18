open Ocaml_opencode_lib

let assert_ cond msg = if not cond then failwith msg

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let () =
  let tabs =
    List.map
      (fun id -> Tui_sidebar.make_tab ~title:id id)
      [ "ses_a"; "ses_b" ]
  in
  let state = Tui_sidebar.create_tabs tabs "ses_a" in
  (* resting: no close glyph *)
  let line = Tui_sidebar.render_tabs_horizontal ~width:80 state in
  assert_ (not (contains line "\u{2715}")) "no close glyph at rest";
  (* hovered inactive tab: glyph + raised bg highlight *)
  let hovered =
    Tui_sidebar.render_tabs_horizontal ~width:80 ~hovered:"ses_b" state
  in
  assert_ (contains hovered "\u{2715}") "close glyph on hover";
  assert_ (hovered <> line) "hover changes rendering";
  (* vertical rail hover: glyph on title row *)
  let rows =
    Tui_sidebar.render_tabs ~width:24 ~height:10 ~hovered:"ses_b" state
  in
  assert_
    (List.exists (fun r -> contains r "\u{2715}") rows)
    "rail close glyph on hover";
  let rows_rest = Tui_sidebar.render_tabs ~width:24 ~height:10 state in
  assert_
    (not (List.exists (fun r -> contains r "\u{2715}") rows_rest))
    "rail no glyph at rest";
  (* close semantics: closing active picks next, closing last empties *)
  let state2, _ = Tui_sidebar.close_tab_by_id state "ses_a" in
  assert_ (state2.Tui_sidebar.active = "ses_b") "close active -> next";
  assert_ (List.length state2.Tui_sidebar.tabs = 1) "one tab left";
  let state3, _ = Tui_sidebar.close_tab_by_id state2 "ses_b" in
  assert_ (state3.Tui_sidebar.tabs = []) "close last empties";
  (* app mouse: hover move sets tab_hovered, render shows glyph,
     leaving clears, click on glyph closes *)
  let session = Session.create_new ~title:"Alpha" () in
  Session.add_user session "hi";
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
            Tui_sidebar.make_tab ~title:"Beta" "ses_beta";
          ]
          sid;
    }
  in
  let mouse kind x y = `Mouse (kind, (x, y), []) in
  (* second cell starts after first; hover its middle *)
  let _, tab, close_x =
    match
      Tui_sidebar.tab_at_horizontal ~width:160 app.Tui_app.tabs 40
    with
    | Some hit -> hit
    | None -> failwith "no tab at 40"
  in
  let app, _ = Tui_app.step_term_event app (mouse `Drag 40 0) in
  assert_ (app.Tui_app.tab_hovered = Some tab.session_id) "hover set";
  let line =
    List.hd (Tui_app.render_lines ~color:false ~width:160 ~height:40 app)
  in
  assert_ (contains line "\u{2715}") "glyph rendered on hover";
  let app, _ = Tui_app.step_term_event app (mouse `Drag 40 20) in
  assert_ (app.Tui_app.tab_hovered = None) "hover clears on leave";
  let app, _ = Tui_app.step_term_event app (mouse `Drag 40 0) in
  let app, _ =
    Tui_app.step_term_event app (mouse (`Press `Left) close_x 0)
  in
  let app, action =
    Tui_app.step_term_event app (mouse `Release close_x 0)
  in
  (match action with
   | Tui_app.Command cmd ->
       assert_ (contains cmd "session.tab.closed:") "close command"
   | _ -> failwith "expected close command");
  assert_
    (List.length app.Tui_app.tabs.Tui_sidebar.tabs = 1)
    "tab closed by glyph click";
  print_endline "test_tabx ok"
