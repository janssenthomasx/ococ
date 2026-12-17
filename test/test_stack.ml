open Ocaml_opencode_lib

let make_state ~width ~height =
  let session = Session.create_new ~title:"Stack" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  Tui_app.create ~width ~height tui

let () =
  (* clamp: real sizes pass through, absurd reports are bounded *)
  assert (Tui_util.clamp_terminal_size 20 5 = (20, 5));
  assert (Tui_util.clamp_terminal_size 500 200 = (500, 200));
  assert (Tui_util.clamp_terminal_size 0 0 = (1, 1));
  assert (Tui_util.clamp_terminal_size (-80) (-24) = (1, 1));
  assert (Tui_util.clamp_terminal_size 30000 30000 = (2000, 1000));
  (* tail map over a frame-sized list that overflowed List.map *)
  let big = List.init 300_000 (fun i -> "line " ^ string_of_int i) in
  let image = Tui_notty.image_of_lines big in
  assert (Notty.I.height image = 300_000);
  let dimmed = Tui_notty.dim_lines big in
  assert (List.length dimmed = 300_000);
  (* every size renders a frame of exactly that height, no crash *)
  List.iter
    (fun (width, height) ->
      let state = make_state ~width ~height in
      let lines =
        Tui_app.render_lines ~color:false ~width ~height state
      in
      assert (List.length lines = max 1 (min 1000 height));
      let image = Tui_app.image_of_state state in
      assert (Notty.I.height image <= 1000);
      assert (Notty.I.width image <= 2000))
    [
      (20, 5);
      (500, 200);
      (0, 0);
      (1, 1);
      (80, 24);
      (30000, 30000);
      (30000, 24);
      (80, 30000);
    ];
  (* resize to an absurd size (Colab-style report) stays bounded *)
  let state = make_state ~width:80 ~height:24 in
  let state, _ = Tui_app.step_term_event state (`Resize (30000, 30000)) in
  assert (Tui_app.width state = 2000);
  assert (Tui_app.height state = 1000);
  let state, _ = Tui_app.step_term_event state (`Resize (0, 0)) in
  assert (Tui_app.width state = 1);
  assert (Tui_app.height state = 1);
  let state, _ = Tui_app.step_term_event state (`Resize (500, 200)) in
  assert (Tui_app.width state = 500);
  assert (Tui_app.height state = 200);
  print_endline "test_stack ok"
