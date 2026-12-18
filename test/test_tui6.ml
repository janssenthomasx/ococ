(* TUI remaining: metadata display names, home prompt vertical
   centering, timeline/fork message dialogs, compact/diff/plugins/
   stats/terminal panels. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let enter = `Key (`ASCII 'M', [ `Ctrl ])
let esc = `Key (`Escape, [])
let step state event = Tui_app.step_term_event state event
let panel_kind state = Option.map fst state.Tui_app.panel
let dialog_kind state = Option.map fst state.Tui_app.dialog

let lines_text state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> String.concat "\n"

let make_state ?(width = 100) ?(height = 40) () =
  let session = Session.create_new ~title:"Fix the parser" () in
  Session.add_user session "first question";
  Session.add_user session "second\nquestion";
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  Tui_app.create ~width ~height tui

let () =
  (* --- metadata display names (promptDisplay labels) --- *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~agent:"build" ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode" session
  in
  assert (Tui.metadata_line tui = "Build · Big Pickle OpenCode");
  let tui =
    Tui.create ~agent:"plan" ~model:"muse-ember-1.1-free"
      ~provider:"opencode" session
  in
  assert (Tui.metadata_line tui = "Plan · muse-ember-1.1-free opencode");
  assert (Tui.titlecase "build" = "Build");

  (* model selection resolves labels from the catalog entries *)
  let state = make_state () in
  let entry =
    {
      Tui_dialog.provider_id = "opencode";
      provider_name = "OpenCode";
      model_id = "mimo-v2.6-flash-free";
      name = "MiMo V2.6 Flash Free";
      favorite = false;
      free = true; detail_text = None; recent_rank = None; favorite_rank = None;
    }
  in
  let state = Tui_app.set_models state [ entry ] in
  let state, action =
    Tui_app.select_dialog state Tui_app.Models
      "opencode/mimo-v2.6-flash-free"
  in
  assert (action = Tui_app.Model_selected "opencode/mimo-v2.6-flash-free");
  assert (
    Tui.metadata_line (Tui_app.tui state)
    = "Build · MiMo V2.6 Flash Free OpenCode");

  (* --- home prompt vertically centered (routes/home.tsx) --- *)
  let session = Session.create_new () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~model_label:"Big Pickle" ~provider_label:"OpenCode"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:100 ~height:40 tui in
  let lines =
    Tui_app.render_lines ~color:false ~width:100 ~height:40 state
  in
  assert (List.length lines = 40);
  let find needle =
    let rec go i = function
      | [] -> -1
      | line :: rest -> if contains line needle then i else go (i + 1) rest
    in
    go 0 lines
  in
  let logo_row = find "█▀▀█" in
  let prompt_row = find "Ask anything" in
  (* block centered: logo well below the top, prompt well above
     the footer, gap between logo block and prompt is 2 rows *)
  assert (logo_row > 5);
  assert (prompt_row > logo_row);
  assert (prompt_row < 34);
  assert (find "shift+tab" = prompt_row + 4);
  (* cursor sits on the prompt input row *)
  (match Tui_app.cursor_of_state state with
   | Some (_, row) -> assert (row = prompt_row)
   | None -> assert false);

  (* --- timeline dialog: user messages newest first --- *)
  let state = make_state () in
  let state, _ = Tui_app.dispatch_command state "session.timeline" in
  assert (dialog_kind state = Some Tui_app.Timeline);
  let text = lines_text state in
  assert (contains text "Search timeline");
  assert (contains text "second question");
  assert (contains text "first question");
  (* enter opens Message Actions for the selected message *)
  let state, _ = step state enter in
  assert (dialog_kind state = Some Tui_app.Message_actions);
  assert (state.Tui_app.message_target <> None);
  let text = lines_text state in
  assert (contains text "Search actions");
  assert (contains text "Jump to");
  assert (contains text "Revert");
  assert (contains text "Copy");
  assert (contains text "Fork");
  (* copy dispatches with the target id *)
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let _, action = step state enter in
  (match action with
   | Tui_app.Command command ->
       assert (contains command "message.copy:msg_")
   | _ -> assert false);

  (* --- fork dialog: Full session first --- *)
  let state = make_state () in
  let state, _ = Tui_app.dispatch_command state "session.fork" in
  assert (dialog_kind state = Some Tui_app.Fork);
  assert (contains (lines_text state) "Fork session"); (* par84: title shown, default Search placeholder *)
  assert (contains (lines_text state) "Full session");
  let _, action = step state enter in
  assert (action = Tui_app.Command "session.fork");
  let state, _ = Tui_app.dispatch_command (make_state ()) "session.fork" in
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  let _, action = step state enter in
  (match action with
   | Tui_app.Command command ->
       assert (contains command "session.fork:msg_")
   | _ -> assert false);

  (* --- compact panel: enter runs compaction --- *)
  let state = make_state () in
  let state, _ = Tui_app.dispatch_command state "session.compact" in
  assert (panel_kind state = Some Tui_app.Compact);
  assert (contains (lines_text state) "Compact session");
  let state, action = step state enter in
  assert (action = Tui_app.Command "session.compact");
  assert (panel_kind state = None);

  (* --- diff/plugins/stats/terminal panels --- *)
  let state = make_state () in
  let state, _ = Tui_app.dispatch_command state "diff.open" in
  assert (panel_kind state = Some Tui_app.Diff);
  assert (contains (lines_text state) "No changes to show");
  let state, _ = step state esc in
  assert (panel_kind state = None);
  let state, _ = Tui_app.dispatch_command state "plugins.list" in
  assert (dialog_kind state = Some Tui_app.Plugins_list);
  assert (contains (lines_text state) "Plugins");
  let state, _ = step state esc in
  let state, _ = Tui_app.dispatch_command state "stats.open" in
  assert (panel_kind state = Some Tui_app.Stats);
  assert (contains (lines_text state) "opencode / stats");
  let state, _ = step state esc in
  let state, _ = Tui_app.dispatch_command state "session.terminal" in
  assert (panel_kind state = Some Tui_app.Terminal);
  assert (contains (lines_text state) "New terminal");
  let _, action = step state enter in
  assert (action = Tui_app.Command "session.terminal");

  print_endline "test_tui6 ok"
