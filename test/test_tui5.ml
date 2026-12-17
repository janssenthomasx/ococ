(* TUI app-layer wiring: go-upsell/btw/goal/execute/alert/export/
   workspace panel kinds, openers and keys; ctrl+alt scroll
   bindings; OSC8 link ranges/click; sticky transcript scroll. *)

open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h
    && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let make_state ?(width = 100) ?(height = 30) ?(new_designs = true) () =
  let session = Session.create_new ~title:"Fix the parser" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let screens =
    {
      Tui_screens.default_data with
      experiments_config = [ ("new-designs", new_designs) ];
    }
  in
  Tui_app.create ~width ~height ~screens tui

let key c = `Key (`ASCII c, [])
let enter = `Key (`ASCII 'M', [ `Ctrl ])
let esc = `Key (`Escape, [])
let ctrl_alt c = `Key (`ASCII (Char.uppercase_ascii c), [ `Ctrl; `Meta ])
let ctrl c = `Key (`ASCII (Char.uppercase_ascii c), [ `Ctrl ])

let step state event = Tui_app.step_term_event state event

let panel_kind state = Option.map fst state.Tui_app.panel

let image_text state =
  Tui_notty.render_to_string ~width:(Tui_app.width state)
    ~height:(Tui_app.height state)
    (Tui_app.image_of_state state)

let () =
  (* --- go-upsell: opens on subscribe, arrows/tab wrap, enter runs --- *)
  let state = Tui_app.open_go_upsell (make_state ()) in
  assert (panel_kind state = Some Tui_app.Go_upsell);
  assert (state.go_selected = "subscribe");
  assert (contains (image_text state) "Free limit reached");
  let state, _ = step state (`Key (`Arrow `Left, [])) in
  assert (state.go_selected = "dismiss");
  let state, _ = step state (`Key (`Tab, [ `Shift ])) in
  assert (state.go_selected = "don't show again");
  let state, _ = step state (`Key (`Tab, [])) in
  assert (state.go_selected = "dismiss");
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  assert (state.go_selected = "subscribe");
  (* subscribe replaces with the connect dialog *)
  let state, action = step state enter in
  assert (action = Tui_app.Go_upsell_action "subscribe");
  assert (panel_kind state = Some Tui_app.Go_upsell_connect);
  assert (contains (image_text state) "Starting authorization");
  (* no attempt: c/enter are inert, esc cancels *)
  let state, action = step state (key 'c') in
  assert (action = Tui_app.Continue);
  let attempt =
    {
      Tui_screens.go_url = "https://opencode.ai/auth";
      go_instructions = Some "Enter code ABCD-12345 in your browser";
    }
  in
  let state = Tui_app.set_go_attempt state (Some attempt) in
  assert (contains (image_text state) "copy code c");
  let _, action = step state (key 'c') in
  assert (action = Tui_app.Go_connect_copy "ABCD-12345");
  let _, action = step state enter in
  assert (action = Tui_app.Go_connect_open "https://opencode.ai/auth");
  let state, action = step state esc in
  assert (action = Tui_app.Go_connect_cancel);
  assert (panel_kind state = None);
  (* dismiss / don't show again clear with the action *)
  let state = Tui_app.open_go_upsell (make_state ()) in
  let state, _ = step state (`Key (`Arrow `Left, [])) in
  let state, action = step state enter in
  assert (action = Tui_app.Go_upsell_action "dismiss");
  assert (panel_kind state = None);
  (* legacy connect: o opens, enter does not *)
  let state =
    Tui_app.open_go_upsell_connect (make_state ~new_designs:false ())
  in
  let state = Tui_app.set_go_attempt state (Some attempt) in
  let _, action = step state enter in
  assert (action = Tui_app.Continue);
  let _, action = step state (key 'o') in
  assert (action = Tui_app.Go_connect_open "https://opencode.ai/auth");

  (* --- btw: copy c, scroll j/k/page/home/end, esc --- *)
  let answer =
    List.init 40 (fun i -> "line " ^ string_of_int i)
    |> String.concat "\n"
  in
  let state =
    Tui_app.open_btw (make_state ()) ~question:"why?" ~answer
  in
  assert (panel_kind state = Some Tui_app.Btw);
  assert (contains (image_text state) "copy response c");
  let state, action = step state (key 'c') in
  assert (action = Tui_app.Btw_copy answer);
  assert state.btw_copied;
  assert (contains (image_text state) "✓ copied");
  let state, _ = step state (key 'j') in
  assert (state.screen_scroll = 1);
  let state, _ = step state (`Key (`Page `Down, [])) in
  assert (state.screen_scroll > 1);
  let state, _ = step state (`Key (`Home, [])) in
  assert (state.screen_scroll = 0);
  let state, _ = step state (`Key (`End, [])) in
  assert (state.screen_scroll > 0);
  let state, _ = step state esc in
  assert (panel_kind state = None);

  (* --- goal: no goal toast; p/r/x by status; scroll --- *)
  let state = Tui_app.open_goal (make_state ()) None in
  assert (panel_kind state = None);
  assert (
    contains
      (Option.value state.toast ~default:"")
      "No goal is set");
  let goal status =
    {
      Tui_screens.goal_objective = "ship it";
      goal_status = status;
      goal_reason = None;
    }
  in
  let state =
    Tui_app.open_goal (make_state ()) (Some (goal Goal_active))
  in
  assert (panel_kind state = Some Tui_app.Goal_panel);
  assert (contains (image_text state) "◎ Active");
  let _, action = step state (key 'r') in
  assert (action = Tui_app.Continue);
  let state, action = step state (key 'p') in
  assert (action = Tui_app.Goal_command "pause");
  assert (panel_kind state = Some Tui_app.Goal_panel);
  let state =
    Tui_app.set_goal state (Some (goal Goal_paused))
  in
  let _, action = step state (key 'r') in
  assert (action = Tui_app.Goal_command "resume");
  let state, action = step state (key 'x') in
  assert (action = Tui_app.Goal_command "clear");
  assert (panel_kind state = None);

  (* --- execute: copy code/output, empty is inert, scroll --- *)
  let view =
    {
      Tui_screens.execute_code = Some "1 + 1";
      execute_output = Some "2";
      execute_status = "Completed";
      execute_failed = false;
      execute_completed = true;
    }
  in
  let state = Tui_app.open_execute (make_state ()) view in
  assert (panel_kind state = Some Tui_app.Execute_panel);
  assert (contains (image_text state) "copy code c");
  let state, action = step state (key 'c') in
  assert (
    action
    = Tui_app.Execute_copy (Tui_screens.Execute_copy_code, "1 + 1"));
  let state, action = step state (key 'o') in
  assert (
    action
    = Tui_app.Execute_copy (Tui_screens.Execute_copy_output, "2"));
  assert (contains (image_text state) "✓ copied");
  let state, _ = step state esc in
  assert (panel_kind state = None);

  (* --- alert: enter confirms, esc does not --- *)
  let state =
    Tui_app.open_alert (make_state ()) ~title:"Heads up"
      ~message:"something happened"
  in
  assert (contains (image_text state) "something happened");
  let state, action = step state esc in
  assert (action = Tui_app.Continue);
  assert (panel_kind state = None);
  let state =
    Tui_app.open_alert (make_state ()) ~title:"Heads up"
      ~message:"something happened"
  in
  let state, action = step state enter in
  assert (action = Tui_app.Alert_confirm);
  assert (panel_kind state = None);

  (* --- export new-designs: rows, change, copy/save --- *)
  let state, _ =
    Tui_app.dispatch_command (make_state ()) "session.export"
  in
  assert (panel_kind state = Some Tui_app.Export_options);
  assert (state.export_row = "format");
  let state, _ = step state (`Key (`Arrow `Right, [])) in
  assert (
    state.export_options.export_format = Tui_screens.Export_json);
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  assert (state.export_row = "location");
  let state, _ = step state (key ' ') in
  assert (
    state.export_options.export_location = Tui_screens.Export_temp);
  let state, _ = step state (`Key (`Arrow `Down, [])) in
  assert (state.export_row = "sanitize");
  let state, _ = step state (`Key (`Arrow `Left, [])) in
  assert state.export_options.export_sanitize;
  let state, action = step state (key 'c') in
  assert (
    match action with
    | Tui_app.Export_confirm (options, "copy") ->
        options.export_format = Tui_screens.Export_json
        && options.export_sanitize
    | _ -> false);
  assert (panel_kind state = None);
  let state = Tui_app.open_export (make_state ()) in
  let _, action = step state enter in
  assert (
    match action with
    | Tui_app.Export_confirm (options, "export") ->
        options.export_format = Tui_screens.Export_markdown
        && options.export_thinking && options.export_tools
    | _ -> false);
  (* export result: c copies (new), enter closes *)
  let state =
    Tui_app.open_export_result (make_state ()) "/tmp/session-x.md"
  in
  assert (contains (image_text state) "Saved to");
  let state, action = step state (key 'c') in
  assert (action = Tui_app.Export_result_copy "/tmp/session-x.md");
  assert state.export_copied;
  let state, action = step state enter in
  assert (action = Tui_app.Export_result_close);
  assert (panel_kind state = None);
  (* legacy export: tab order, radio/checkbox, Copy/Export *)
  let state = Tui_app.open_export (make_state ~new_designs:false ()) in
  assert (state.export_options.export_active = "markdown");
  let state, _ = step state (`Key (`Tab, [])) in
  assert (state.export_options.export_active = "json");
  let state, _ = step state enter in
  assert (
    state.export_options.export_format = Tui_screens.Export_json);
  let state, _ = step state (`Key (`Tab, [])) in
  assert (state.export_options.export_active = "sanitize");
  let state, _ = step state enter in
  assert state.export_options.export_sanitize;
  let state, _ = step state (`Key (`Tab, [])) in
  assert (state.export_options.export_active = "copy");
  let state, _ = step state (`Key (`Tab, [ `Shift ])) in
  assert (state.export_options.export_active = "sanitize");
  let state, _ = step state (`Key (`Tab, [])) in
  let state, _ = step state (`Key (`Tab, [])) in
  assert (state.export_options.export_active = "export");
  let _, action = step state enter in
  assert (
    match action with
    | Tui_app.Export_confirm (_, "export") -> true
    | _ -> false);
  (* legacy export result: c inert *)
  let state =
    Tui_app.open_export_result (make_state ~new_designs:false ())
      "/tmp/session-x.md"
  in
  let _, action = step state (key 'c') in
  assert (action = Tui_app.Continue);

  (* --- workspace file changes --- *)
  let files =
    [
      {
        Tui_screens.change_file = "lib/a.ml";
        change_status = "modified";
        change_additions = 3;
        change_deletions = 1;
      };
    ]
  in
  let state = Tui_app.open_workspace_changes (make_state ()) files in
  assert (panel_kind state = Some Tui_app.Workspace_changes);
  assert (contains (image_text state) "File Changes Found");
  let state, action = step state enter in
  assert (action = Tui_app.Workspace_changes_choice "yes");
  assert (panel_kind state = None);
  let state = Tui_app.open_workspace_changes (make_state ()) files in
  let _, action = step state esc in
  assert (action = Tui_app.Workspace_changes_cancel);
  (* custom confirm key replaces enter *)
  let state =
    Tui_app.open_workspace_changes ~confirm:("delete", "d")
      (make_state ()) files
  in
  let state, action = step state enter in
  assert (action = Tui_app.Continue);
  let _, action = step state (key 'd') in
  assert (action = Tui_app.Workspace_changes_choice "yes");
  (* legacy: opens on yes, left/right clamp, enter chooses *)
  let state =
    Tui_app.open_workspace_changes (make_state ~new_designs:false ())
      files
  in
  assert (state.workspace_changes_active = "yes");
  let state, _ = step state (`Key (`Arrow `Right, [])) in
  assert (state.workspace_changes_active = "yes");
  let state, _ = step state (`Key (`Arrow `Left, [])) in
  assert (state.workspace_changes_active = "no");
  let _, action = step state enter in
  assert (action = Tui_app.Workspace_changes_choice "no");

  (* --- ctrl+alt scroll bindings + home/end/ctrl+g --- *)
  let state = make_state ~width:80 ~height:24 () in
  (* seed a long transcript through the session *)
  for i = 1 to 60 do
    Session.add_user (Tui_app.tui state).Tui.session
      ("message " ^ string_of_int i)
  done;
  let state, _ = step state (ctrl_alt 'b') in
  assert (state.transcript_offset <> None);
  let after_page_up = state.transcript_offset in
  let state, _ = step state (ctrl_alt 'y') in
  assert (
    match (after_page_up, state.transcript_offset) with
    | Some a, Some b -> b = max 0 (a - 1)
    | _ -> false);
  let state, _ = step state (ctrl_alt 'e') in
  let state, _ = step state (ctrl_alt 'u') in
  let state, _ = step state (ctrl 'g') in
  assert (state.transcript_offset = Some 0);
  let state, _ = step state (ctrl_alt 'g') in
  assert (state.transcript_offset = None);
  let state, _ = step state (`Key (`Home, [])) in
  assert (state.transcript_offset = Some 0);
  let state, _ = step state (`Key (`End, [])) in
  assert (state.transcript_offset = None);
  let state, _ = step state (ctrl_alt 'f') in
  assert (state.transcript_offset = None);

  (* --- sticky scroll: submit re-sticks, streaming pins --- *)
  let state, _ = step state (`Key (`Home, [])) in
  assert (state.transcript_offset = Some 0);
  let state =
    List.fold_left
      (fun state c -> fst (step state (key c)))
      state [ 'h'; 'i' ]
  in
  let state, action = step state enter in
  assert (action = Tui_app.Submit "hi");
  assert (state.transcript_offset = None);
  (* away from bottom: new content does not move the offset *)
  let state, _ = step state (ctrl_alt 'b') in
  let pinned = state.transcript_offset in
  Session.add_user (Tui_app.tui state).Tui.session "later message";
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
  in
  assert (List.length lines = 24);
  assert (state.transcript_offset = pinned);

  (* --- OSC8 / urlRanges (ui/link.tsx) --- *)
  assert (
    Tui_notty.url_ranges "see https://example.com/a, then"
    = [ (4, 25, "https://example.com/a") ]);
  assert (
    Tui_notty.url_ranges "(https://example.com/a)"
    = [ (1, 22, "https://example.com/a") ]);
  assert (Tui_notty.url_ranges "no links here" = []);
  assert (Tui_notty.url_ranges "https:// " = []);
  assert (
    Tui_notty.osc8 ~href:"https://example.com" "x"
    = "\027]8;;https://example.com\027\\x\027]8;;\027\\");
  assert (
    Tui_notty.link_at_lines [ "go https://example.com/x end" ] ~x:5
      ~y:0
    = Some "https://example.com/x");
  assert (
    Tui_notty.link_at_lines [ "go https://example.com/x end" ] ~x:2
      ~y:0
    = None);

  (* plain click on a transcript URL opens it; drag does not *)
  let state = make_state ~width:80 ~height:24 () in
  Session.add_user (Tui_app.tui state).Tui.session
    "see https://example.com/page please";
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
  in
  let rec find_url y = function
    | [] -> assert false
    | line :: rest ->
        if contains line "https://example.com/page" then (y, line)
        else find_url (y + 1) rest
  in
  let y, line = find_url 0 lines in
  let x =
    let rec go i =
      if String.sub line i 5 = "https" then i else go (i + 1)
    in
    go 0
  in
  let state, _ =
    step state (`Mouse (`Press `Left, (x + 2, y), []))
  in
  let _, action =
    step state (`Mouse (`Release, (x + 2, y), []))
  in
  assert (action = Tui_app.Open_url "https://example.com/page");
  let state, _ =
    step state (`Mouse (`Press `Left, (x + 2, y), []))
  in
  let _, action =
    step state (`Mouse (`Release, (x + 6, y), []))
  in
  assert (action <> Tui_app.Open_url "https://example.com/page");

  (* mouse: go-upsell button hover selects, click runs *)
  let state = Tui_app.open_go_upsell (make_state ()) in
  let lines =
    String.split_on_char '\n' (image_text state)
  in
  let rec find_label label y = function
    | [] -> assert false
    | line :: rest ->
        if contains line label then
          let rec go i =
            if String.sub line i (String.length label) = label then i
            else go (i + 1)
          in
          (go 0, y)
        else find_label label (y + 1) rest
  in
  let x, y = find_label "dismiss" 0 lines in
  let state, _ = step state (`Mouse (`Drag, (x + 1, y), [])) in
  assert (state.go_selected = "dismiss");
  let state, _ =
    step state (`Mouse (`Press `Left, (x + 1, y), []))
  in
  let state, action =
    step state (`Mouse (`Release, (x + 1, y), []))
  in
  assert (action = Tui_app.Go_upsell_action "dismiss");
  assert (panel_kind state = None);
  (* click on the go URL opens it instead of closing *)
  let state = Tui_app.open_go_upsell (make_state ()) in
  let lines = String.split_on_char '\n' (image_text state) in
  let x, y = find_label "https://opencode.ai/go" 0 lines in
  let state, _ =
    step state (`Mouse (`Press `Left, (x + 2, y), []))
  in
  let _, action =
    step state (`Mouse (`Release, (x + 2, y), []))
  in
  assert (action = Tui_app.Open_url "https://opencode.ai/go");

  print_endline "test_tui5 ok"
