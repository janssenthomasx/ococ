open Ocaml_opencode_lib

(* Slash/startup latency: dialog data refresh and the models
   catalog load off the render path (async refresh in
   Tui_wiring.run, deferred catalog in root_tui, git-scan TTL
   cache in Tui_data.screens_of_env). What is unit-testable here:
   every home/session state paints a frame of exactly the
   terminal height (no extra row pushing the frame up), the
   cursor stays inside it, and a refresh landing after the
   first frame fills the default model + display labels. *)

let make_state ~width ~height ?(history = false) () =
  let session = Session.create_new ~title:"Perf" () in
  if history then begin
    Session.add_user session "hi there, a fairly long user message";
    Session.add_assistant session
      "Hello! Here is a long assistant reply that wraps across \
       multiple lines in the transcript waterfall area for sure."
  end;
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  Tui_app.create ~width ~height tui

let type_text state text =
  String.fold_left
    (fun state c ->
      fst (Tui_app.step_term_event state (`Key (`ASCII c, []))))
    state text

let check state =
  let width = Tui_app.width state and height = Tui_app.height state in
  let lines = Tui_app.render_lines ~color:false ~width ~height state in
  let image = Tui_app.image_of_state state in
  assert (List.length lines = height);
  assert (Notty.I.height image = height);
  assert (Notty.I.width image <= width);
  match Tui_app.cursor_of_state state with
  | Some (x, y) -> assert (x >= 0 && x < width && y >= 0 && y < height)
  | None -> ()

let () =
  List.iter
    (fun (width, height) ->
      let home = make_state ~width ~height () in
      check home;
      check (type_text home "hello");
      check (type_text home "/mod");
      let session = make_state ~width ~height ~history:true () in
      check session;
      check (type_text session "hello world");
      check (type_text session "/mod");
      check (type_text session (String.make (width * 3) 'x')))
    [ (80, 24); (120, 40); (200, 50); (60, 20); (40, 12) ];
  (* catalog landing after the first frame: empty selection
     fills from the refresh default, labels/context sync *)
  let session = Session.create_new ~title:"Perf" () in
  let tui =
    Tui.create ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  assert ((Tui_app.tui state).Tui.model = "");
  let entry : Tui_dialog.model_entry =
    {
      provider_id = "opencode";
      provider_name = "OpenCode";
      model_id = "big-pickle";
      name = "Big Pickle";
      favorite = false;
      free = true;
      detail_text = None;
      recent_rank = None; favorite_rank = None;
    }
  in
  let data =
    {
      Tui_wiring.empty_data with
      models = [ entry ];
      default_model = Some ("opencode", "big-pickle");
      context_limits = [ ("opencode/big-pickle", 200000) ];
    }
  in
  let state = Tui_wiring.refresh_data state data in
  let tui = Tui_app.tui state in
  assert (tui.Tui.model = "big-pickle");
  assert (tui.Tui.provider = "opencode");
  assert (tui.Tui.model_label = "Big Pickle");
  assert (tui.Tui.provider_label = "OpenCode");
  assert (tui.Tui.context_limit = Some 200000);
  check state;
  (* an existing selection is not overwritten by the default *)
  let state = Tui_wiring.refresh_data state Tui_wiring.empty_data in
  assert ((Tui_app.tui state).Tui.model = "big-pickle");
  print_endline "test_slash_perf ok"
