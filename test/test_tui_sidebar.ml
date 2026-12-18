open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let join lines = String.concat "\n" lines

let () =
  (* layout constants (ui/layout.ts) *)
  assert (Tui_sidebar.sidebar_width = 42);
  assert (Tui_sidebar.tabs_compact_breakpoint = 12);
  assert (Tui_sidebar.tabs_fit_vertically 106);
  assert (not (Tui_sidebar.tabs_fit_vertically 105));
  assert (Tui_sidebar.clamp_tabs_width 100 200 = 72);
  assert (Tui_sidebar.clamp_tabs_width 1 200 = 5);
  assert (Tui_sidebar.money 1234.5 = "$1,234.50");
  assert (Tui_sidebar.group_thousands 1234567 = "1,234,567");
  (* sidebar: title, context/cost, limit, mcp, todo, directory *)
  let sidebar =
    Tui_sidebar.create_sidebar ~title:"Fix the parser" ~tokens:123456
      ~percent:42 ~cost:1.25 ~limit_left:9.5
      ~mcp:
        [
          { Tui_sidebar.name = "github"; status = Tui_sidebar.Connected };
          { Tui_sidebar.name = "linear"; status = Tui_sidebar.Failed };
        ]
      ~todos:
        [
          { Tui_sidebar.content = "Write code"; status = Tui_sidebar.Completed };
          { Tui_sidebar.content = "Run tests"; status = Tui_sidebar.In_progress };
        ]
      ~directory:"~/proj:main" ~color_enabled:false ()
  in
  let lines = Tui_sidebar.render_sidebar ~height:30 sidebar in
  assert (List.length lines = 30);
  List.iter
    (fun line -> assert (Tui.text_width line = 42))
    lines;
  let text = join lines in
  assert (contains text "  Fix the parser");
  assert (contains text "Context");
  assert (contains text "123,456 tokens");
  assert (contains text "42% used");
  assert (contains text "$1.25 spent");
  assert (contains text "Limit");
  assert (contains text "$9.50 remaining");
  assert (contains text "MCP");
  assert (contains text "• github");
  assert (contains text "Connected");
  assert (contains text "Error");
  assert (contains text "Todo");
  assert (contains text "[✓] Write code");
  assert (contains text "[•] Run tests");
  assert (contains text "~/proj:main");
  (* section order: Context, Limit, MCP, Todo (builtins.ts) *)
  let pos needle =
    let rec go i =
      if String.sub text i (String.length needle) = needle then i
      else go (i + 1)
    in
    go 0
  in
  assert (pos "Context" < pos "Limit");
  assert (pos "Limit" < pos "MCP");
  assert (pos "MCP" < pos "Todo");
  (* empty sidebar sections are hidden *)
  let bare =
    Tui_sidebar.create_sidebar ~color_enabled:false ()
    |> Tui_sidebar.render_sidebar ~height:10
    |> join
  in
  assert (not (contains bare "Context"));
  assert (not (contains bare "Todo"));
  assert (contains bare "Untitled session");
  (* collapsed todo/mcp summaries when more than 2 *)
  let collapsed =
    Tui_sidebar.create_sidebar ~todo_open:false ~mcp_open:false
      ~todos:
        [
          { Tui_sidebar.content = "a"; status = Tui_sidebar.Pending };
          { Tui_sidebar.content = "b"; status = Tui_sidebar.In_progress };
          { Tui_sidebar.content = "c"; status = Tui_sidebar.Completed };
        ]
      ~mcp:
        [
          { Tui_sidebar.name = "a"; status = Tui_sidebar.Connected };
          { Tui_sidebar.name = "b"; status = Tui_sidebar.Failed };
          { Tui_sidebar.name = "c"; status = Tui_sidebar.Needs_auth };
        ]
      ~color_enabled:false ()
    |> Tui_sidebar.render_sidebar ~height:20
    |> join
  in
  assert (contains collapsed "▶ Todo (2 remaining)");
  assert (contains collapsed "▶ MCP (1 active, 2 errors)");
  (* onboarding card only at height >= 22 *)
  let onboarding =
    Tui_sidebar.create_sidebar ~onboarding:true ~color_enabled:false ()
  in
  assert
    (contains
       (join (Tui_sidebar.render_sidebar ~height:30 onboarding))
       "Getting started");
  assert
    (not
       (contains
          (join (Tui_sidebar.render_sidebar ~height:20 onboarding))
          "Getting started"));
  (* sidebar toggle + overlay close rule *)
  let sidebar = Tui_sidebar.create_sidebar ~color_enabled:false () in
  let sidebar =
    Tui_sidebar.step_sidebar ~total_width:200 ~tabs_width:42 sidebar
      Tui_sidebar.Leader_b
  in
  assert (not sidebar.visible);
  let sidebar =
    Tui_sidebar.step_sidebar ~total_width:200 ~tabs_width:42 sidebar
      Tui_sidebar.Leader_b
  in
  assert sidebar.visible;
  let wide =
    Tui_sidebar.step_sidebar ~total_width:200 ~tabs_width:42 sidebar
      Tui_sidebar.Escape
  in
  assert wide.visible;
  let narrow =
    Tui_sidebar.step_sidebar ~total_width:150 ~tabs_width:42 sidebar
      Tui_sidebar.Escape
  in
  assert (not narrow.visible);
  (* session tabs model *)
  let tabs =
    [
      Tui_sidebar.make_tab ~title:"First" ~detail:"proj" "ses_1";
      Tui_sidebar.make_tab ~title:"Second" ~detail:"proj ⎇ feat"
        ~unread:Tui_sidebar.Activity "ses_2";
      Tui_sidebar.make_tab "ses_3";
    ]
  in
  assert (Tui_sidebar.tab_title (List.nth tabs 2) = "Untitled session");
  assert (
    Tui_sidebar.tab_detail ~project:"proj" ~current:(Some "feat")
      ~default_branch:(Some "main") ~worktree:true
    = "proj ⎇ feat");
  assert (
    Tui_sidebar.tab_detail ~project:"proj" ~current:(Some "main")
      ~default_branch:(Some "main") ~worktree:true
    = "proj");
  let state =
    Tui_sidebar.create_tabs ~color_enabled:false tabs "ses_1"
  in
  let rendered = Tui_sidebar.render_tabs ~height:12 state in
  assert (List.length rendered = 12);
  let text = join rendered in
  assert (contains text "1  First");
  assert (contains text "2  Second");
  assert (contains text "proj ⎇ feat");
  (* next/previous wrap, unread jump, digit select *)
  let state, action = Tui_sidebar.step_tabs state Tui_sidebar.Ctrl_tab in
  assert (action = Tui_sidebar.Activate "ses_2");
  let state, _ = Tui_sidebar.step_tabs state Tui_sidebar.Ctrl_tab in
  assert (state.active = "ses_3");
  let state, _ = Tui_sidebar.step_tabs state Tui_sidebar.Ctrl_tab in
  assert (state.active = "ses_1");
  let state, _ =
    Tui_sidebar.step_tabs state Tui_sidebar.Alt_shift_down
  in
  assert (state.active = "ses_2");
  (* 2.6.3 pin: the active tab sits first, so digit 1 selects the
     current tab (ses_2 after the unread jump). *)
  let state, _ =
    Tui_sidebar.step_tabs state (Tui_sidebar.Leader_digit 1)
  in
  assert (state.active = "ses_2");
  (* close picks the neighbour, reopen restores position *)
  let state, action = Tui_sidebar.step_tabs state Tui_sidebar.Leader_w in
  assert (action = Tui_sidebar.Closed "ses_2");
  assert (state.active = "ses_3");
  assert (List.length state.tabs = 2);
  let state, action =
    Tui_sidebar.step_tabs state Tui_sidebar.Ctrl_shift_t
  in
  assert (action = Tui_sidebar.Reopened "ses_2");
  assert (state.active = "ses_2");
  assert ((List.hd state.tabs).session_id = "ses_2");
  (* move + history *)
  let moved = Tui_sidebar.move_tab state.tabs "ses_1" 2 in
  assert ((List.nth moved 2).session_id = "ses_1");
  let state, _ = Tui_sidebar.step_tabs state Tui_sidebar.Ctrl_tab in
  let state, _ = Tui_sidebar.step_tabs state Tui_sidebar.Ctrl_tab in
  (* rotate cycle from ses_2: ses_3 then ses_1 *)
  assert (state.active = "ses_1");
  (* compact rail shows the search control *)
  let compact =
    Tui_sidebar.render_tabs ~width:5 ~height:10 state |> join
  in
  assert (contains compact "⌕");
  (* composer: order, busy default, switch, close, hints *)
  assert (
    Tui_sidebar.busy_tab ~scripts:1 ~subagents:2 ~shells:1
    = Tui_sidebar.Subagents);
  assert (
    Tui_sidebar.busy_tab ~scripts:1 ~subagents:0 ~shells:1
    = Tui_sidebar.Scripts);
  assert (
    Tui_sidebar.busy_tab ~scripts:0 ~subagents:0 ~shells:1
    = Tui_sidebar.Shell);
  let composer =
    Tui_sidebar.create_composer ~open_:true
      ~registered:
        [ Tui_sidebar.Shell; Tui_sidebar.Subagents; Tui_sidebar.Scripts ]
      ~entries:
        [
          (Tui_sidebar.Subagents, [ "explore: find files" ]);
          (Tui_sidebar.Shell, [ "ls -la" ]);
        ]
      ~color_enabled:false ()
  in
  assert (composer.active_tab = Tui_sidebar.Subagents);
  let text =
    Tui_sidebar.render_composer ~width:60 composer |> join
  in
  assert (contains text "Subagents  Shell  Scripts");
  assert (contains text "esc");
  assert (contains text "explore: find files");
  assert (contains text "interrupt ctrl+d");
  assert (contains text "tabs ←/→");
  let composer, _ = Tui_sidebar.step_composer composer Tui_sidebar.Right in
  assert (composer.active_tab = Tui_sidebar.Shell);
  let composer, action =
    Tui_sidebar.step_composer composer Tui_sidebar.Return
  in
  assert (action = Tui_sidebar.Select_entry (Tui_sidebar.Shell, 0));
  let composer, action =
    Tui_sidebar.step_composer composer Tui_sidebar.Ctrl_d
  in
  assert (action = Tui_sidebar.Interrupt_entry (Tui_sidebar.Shell, 0));
  let composer, _ = Tui_sidebar.step_composer composer Tui_sidebar.Left in
  assert (composer.active_tab = Tui_sidebar.Subagents);
  let composer, action =
    Tui_sidebar.step_composer composer Tui_sidebar.Composer_escape
  in
  assert (action = Tui_sidebar.Close_composer);
  assert (not composer.open_);
  assert (Tui_sidebar.render_composer ~width:60 composer = []);
  (* empty composer tab text *)
  let empty =
    Tui_sidebar.create_composer ~open_:true ~color_enabled:false ()
  in
  assert
    (contains
       (join (Tui_sidebar.render_composer ~width:60 empty))
       "No active subagents");
  print_endline "test_tui_sidebar ok"
