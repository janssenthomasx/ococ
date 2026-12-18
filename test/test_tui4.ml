(* TUI remaining legacy footers (go-upsell / shell-output /
   workspace file changes / btw / goal / execute / alert /
   export), session.toggle.scrollbar, and the transcript
   independent scroll state (routes/session scrollbox). *)

open Ocaml_opencode_lib

let theme = Tui_theme.default

let render ~width ~height img =
  Tui_notty.render_to_string ~width ~height img

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle
        || go (i + 1))
  in
  needle = "" || go 0

let () =
  (* --- go-upsell main panel: same in both designs --- *)
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.go_upsell_image ~theme ~width:80 ~height:24 ())
  in
  assert (contains text "Free limit reached");
  assert (contains text "You've used today's free messages.");
  assert (contains text "https://opencode.ai/go");
  assert (contains text "don't show again");
  assert (contains text "dismiss");
  assert (contains text "subscribe");
  (* narrow (<52): buttons stack in a column *)
  let narrow =
    render ~width:44 ~height:30
      (Tui_pixel.go_upsell_image ~theme ~width:44 ~height:30 ())
  in
  assert (contains narrow "don't show again");
  assert (contains narrow "subscribe");

  (* --- go-upsell connect view footers --- *)
  let attempt =
    {
      Tui_screens.go_url = "https://opencode.ai/auth";
      go_instructions = Some "Enter code ABCD-12345 in your browser";
    }
  in
  assert (Tui_screens.go_upsell_has_code "code ABCD-12345 here");
  assert (not (Tui_screens.go_upsell_has_code "no code here"));
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.go_upsell_connect_image ~new_designs:true ~theme
         ~width:80 ~height:24 ~attempt ())
  in
  assert (contains text "Connect an integration");
  assert (contains text "Waiting for authorization");
  assert (contains text "copy code c");
  assert (contains text "open link enter");
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.go_upsell_connect_image ~new_designs:false ~theme
         ~width:80 ~height:24 ~attempt ())
  in
  assert (contains text "open o");
  assert (contains text "copy c");
  assert (not (contains text "open link"));
  (* no attempt yet: starting, no footer actions *)
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.go_upsell_connect_image ~new_designs:false ~theme
         ~width:80 ~height:24 ())
  in
  assert (contains text "Starting authorization");
  assert (not (contains text "open o"));

  (* --- shell-output legacy footer: scroll/follow/back, no copy --- *)
  let view =
    {
      Tui_screens.shell_command = "ls -la";
      shell_status = Tui_screens.Shell_exited (Some 0);
      shell_output = Some "file.txt";
      shell_omitted = false;
      shell_error = None;
    }
  in
  let text =
    render ~width:100 ~height:30
      (Tui_pixel.shell_image ~new_designs:false ~theme ~width:100
         ~height:30 ~copied:None view)
  in
  assert (contains text "Shell output");
  assert (contains text "scroll");
  assert (contains text "follow end");
  assert (contains text "back esc");
  assert (not (contains text "copy command"));
  let text =
    render ~width:100 ~height:30
      (Tui_pixel.shell_image ~new_designs:true ~theme ~width:100
         ~height:30 ~copied:None view)
  in
  assert (contains text "copy command c");
  assert (contains text "copy output o");

  (* --- workspace file changes --- *)
  let files =
    [
      {
        Tui_screens.change_file = "src/main.ml";
        change_status = "modified";
        change_additions = 12;
        change_deletions = 3;
      };
      {
        Tui_screens.change_file = "new.txt";
        change_status = "added";
        change_additions = 5;
        change_deletions = 0;
      };
    ]
  in
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.workspace_file_changes_image ~new_designs:true ~theme
         ~width:80 ~height:24 files)
  in
  assert (contains text "File Changes Found");
  assert (contains text "Do you want to move these changes");
  assert (contains text "src/main.ml");
  assert (contains text "+12");
  assert (contains text "-3");
  assert (contains text "cancel esc");
  assert (contains text "confirm enter");
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.workspace_file_changes_image ~new_designs:false ~theme
         ~width:80 ~height:24 files)
  in
  assert (contains text "no");
  assert (contains text "yes");
  assert (not (contains text "cancel esc"));

  (* --- btw answer --- *)
  let text =
    render ~width:100 ~height:30
      (Tui_pixel.btw_image ~new_designs:true ~theme ~width:100
         ~height:30 ~copied:false ~question:"what is this?"
         ~answer:"It is a test." ())
  in
  assert (contains text "/btw");
  assert (contains text "what is this?");
  assert (contains text "It is a test.");
  assert (contains text "copy response c");
  let text =
    render ~width:100 ~height:30
      (Tui_pixel.btw_image ~new_designs:false ~theme ~width:100
         ~height:30 ~copied:true ~question:"what is this?"
         ~answer:"It is a test." ())
  in
  assert (contains text "✓ copied");
  assert (contains text "scroll j/k");

  (* --- goal dialog --- *)
  let goal status =
    {
      Tui_screens.goal_objective = "Ship the replica";
      goal_status = status;
      goal_reason = Some "because";
    }
  in
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.goal_image ~new_designs:true ~theme ~width:80
         ~height:24 (goal Tui_screens.Goal_active))
  in
  assert (contains text "Goal");
  assert (contains text "Ship the replica");
  assert (contains text "Active");
  assert (contains text "pause p");
  assert (contains text "clear x");
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.goal_image ~new_designs:false ~theme ~width:80
         ~height:24 (goal Tui_screens.Goal_paused))
  in
  assert (contains text "Paused");
  assert (contains text "resume r");
  assert (contains text "clear x");
  assert (
    Tui_screens.goal_actions Tui_screens.Goal_complete
    = [ ("clear", "x") ]);

  (* --- execute dialog --- *)
  let view =
    {
      Tui_screens.execute_code = Some "let x = 1\nlet y = 2";
      execute_output = Some "done";
      execute_status = "Completed · 1.2s";
      execute_failed = false;
      execute_completed = true;
    }
  in
  let text =
    render ~width:100 ~height:30
      (Tui_pixel.execute_image ~new_designs:true ~theme ~width:100
         ~height:30 ~copied:None view)
  in
  assert (contains text "execute");
  assert (contains text "Completed");
  assert (contains text "Code");
  assert (contains text "Output");
  assert (contains text "let x = 1");
  assert (contains text "copy code c");
  assert (contains text "copy output o");
  let text =
    render ~width:100 ~height:30
      (Tui_pixel.execute_image ~new_designs:false ~theme ~width:100
         ~height:30 ~copied:(Some Tui_screens.Execute_copy_code) view)
  in
  assert (contains text "scroll");
  assert (contains text "✓ copied");
  assert (contains text "back esc");

  (* --- alert --- *)
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.alert_image ~new_designs:true ~theme ~width:80
         ~height:24 ~title:"Heads up" ~message:"Something happened" ())
  in
  assert (contains text "Heads up");
  assert (contains text "Something happened");
  assert (contains text "ok enter");
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.alert_image ~new_designs:false ~theme ~width:80
         ~height:24 ~title:"Heads up" ~message:"Something happened" ())
  in
  assert (contains text "ok");
  assert (not (contains text "ok enter"));

  (* --- export options --- *)
  let options =
    {
      Tui_screens.export_format = Tui_screens.Export_markdown;
      export_location = Tui_screens.Export_project;
      export_thinking = true;
      export_tools = false;
      export_sanitize = false;
      export_active = "markdown";
    }
  in
  let text =
    render ~width:80 ~height:30
      (Tui_pixel.export_options_image ~new_designs:true ~theme
         ~width:80 ~height:30 options)
  in
  assert (contains text "Export session");
  assert (contains text "copy c");
  assert (contains text "save to file enter");
  let text =
    render ~width:80 ~height:30
      (Tui_pixel.export_options_image ~new_designs:false ~theme
         ~width:80 ~height:30 options)
  in
  assert (contains text "Export as:");
  assert (contains text "Markdown");
  assert (contains text "Include thinking");
  assert (contains text "Copy");
  assert (contains text "Export");
  let json_options =
    {
      options with
      Tui_screens.export_format = Tui_screens.Export_json;
      export_active = "json";
    }
  in
  let text =
    render ~width:80 ~height:30
      (Tui_pixel.export_options_image ~new_designs:false ~theme
         ~width:80 ~height:30 json_options)
  in
  assert (contains text "Sanitize sensitive data");

  (* --- export result --- *)
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.export_result_image ~new_designs:true ~theme
         ~width:80 ~height:24 ~copied:false ~path:"/tmp/session.md" ())
  in
  assert (contains text "Session exported");
  assert (contains text "/tmp/session.md");
  assert (contains text "copy path c");
  let text =
    render ~width:80 ~height:24
      (Tui_pixel.export_result_image ~new_designs:false ~theme
         ~width:80 ~height:24 ~copied:false ~path:"/tmp/session.md" ())
  in
  assert (contains text "Close");
  assert (not (contains text "copy path"));

  (* --- session.toggle.scrollbar + transcript scroll state --- *)
  let session = Session.create_new ~title:"Scroll test" () in
  for i = 1 to 40 do
    Session.add_user session (Printf.sprintf "message %02d" i)
  done;
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:80 ~height:24 tui in
  assert (state.Tui_app.transcript_offset = None);
  assert (not state.screens.session_scrollbar);
  let total, view, max_offset, offset =
    Tui_app.transcript_metrics state
  in
  assert (total > view);
  assert (max_offset = total - view);
  assert (offset = max_offset);
  (* toggle flips config value and reports Setting_changed *)
  let state, action =
    Tui_app.dispatch_command state "session.toggle.scrollbar"
  in
  assert state.screens.session_scrollbar;
  assert (
    action
    = Tui_app.Setting_changed
        ("session.scrollbar", Tui_dialogs.SBool true));
  let state, action =
    Tui_app.dispatch_command state "session.toggle.scrollbar"
  in
  assert (not state.screens.session_scrollbar);
  assert (
    action
    = Tui_app.Setting_changed
        ("session.scrollbar", Tui_dialogs.SBool false));
  (* page up unsticks by view/2 *)
  let state, _ = Tui_app.dispatch_command state "session.page.up" in
  assert (
    state.transcript_offset
    = Some (max_offset - max 1 (view / 2)));
  (* first goes to the top *)
  let state, _ = Tui_app.dispatch_command state "session.first" in
  assert (state.transcript_offset = Some 0);
  (* content window follows the offset: first message visible,
     last message not *)
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
    |> String.concat "\n"
  in
  assert (contains lines "message 01");
  assert (not (contains lines "message 40"));
  (* line down moves one line *)
  let state, _ = Tui_app.dispatch_command state "session.line.down" in
  assert (state.transcript_offset = Some 1);
  (* half page down moves view/4 *)
  let state, _ =
    Tui_app.dispatch_command state "session.half.page.down"
  in
  assert (state.transcript_offset = Some (1 + max 1 (view / 4)));
  (* last re-sticks to the bottom *)
  let state, _ = Tui_app.dispatch_command state "session.last" in
  assert (state.transcript_offset = None);
  let lines =
    Tui_app.render_lines ~color:false ~width:80 ~height:24 state
    |> String.concat "\n"
  in
  assert (contains lines "message 40");
  (* scrolling down past the bottom clamps and re-sticks *)
  let state, _ = Tui_app.dispatch_command state "session.page.up" in
  let state, _ = Tui_app.dispatch_command state "session.page.down" in
  let state, _ = Tui_app.dispatch_command state "session.page.down" in
  assert (state.transcript_offset = None);
  (* mouse wheel up unsticks by 3, wheel down returns *)
  let state, _ =
    Tui_app.step_term_event state
      (`Mouse (`Press (`Scroll `Up), (10, 5), []))
  in
  assert (state.transcript_offset = Some (max_offset - 3));
  let state, _ =
    Tui_app.step_term_event state
      (`Mouse (`Press (`Scroll `Down), (10, 5), []))
  in
  assert (state.transcript_offset = None);
  (* PageUp key routes to session.page.up *)
  let state, _ =
    Tui_app.step_term_event state (`Key (`Page `Up, []))
  in
  assert (
    state.transcript_offset
    = Some (max_offset - max 1 (view / 2)));
  print_endline "test_tui4 ok"
