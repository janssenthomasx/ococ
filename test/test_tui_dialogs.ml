open Ocaml_opencode_lib

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  needle = "" || go 0

let () =
  (* DialogHelp *)
  assert (Tui_dialogs.help_title = "Help");
  assert (
    Tui_dialogs.help_text "ctrl+p"
    = "Press ctrl+p to see all available actions and commands in any context.");
  assert (Tui_dialogs.help_step Tui_dialog.Enter = `Close);
  assert (Tui_dialogs.help_step Tui_dialog.Escape = `Close);
  assert (Tui_dialogs.help_step (Tui_dialog.Char "x") = `Continue);
  (* DialogStatus *)
  assert (Tui_dialogs.status_lines [] = [ "No MCP servers" ]);
  let servers : Tui_dialogs.mcp_server list =
    [
      { name = "a"; status = "connected"; error = None; integration_id = None };
      {
        name = "b";
        status = "failed";
        error = Some "boom";
        integration_id = None;
      };
      { name = "c"; status = "disabled"; error = None; integration_id = None };
      {
        name = "d";
        status = "needs_auth";
        error = Some "login";
        integration_id = Some "int_d";
      };
    ]
  in
  assert (
    Tui_dialogs.status_lines servers
    = [
        "4 MCP servers";
        "• a Connected";
        "• b boom";
        "• c Disabled in configuration";
        "• d Needs authentication: login";
      ]);
  assert (
    List.hd (Tui_dialogs.status_lines [ List.hd servers ]) = "1 MCP server");
  (* DialogDebug *)
  let entries =
    Tui_dialogs.debug_entries ~version:"2.5.1" ~channel:"latest"
      ~date:"2026-12-16T00:00:00.000Z" ~os:"linux" ~terminal:"xterm"
      ~session_id:None ~model:(Some "opencode/muse-ember-1.1-free")
  in
  assert (List.length entries = 6);
  assert (contains (Tui_dialogs.debug_copy_text entries) "Version: 2.5.1 (latest)");
  assert (contains (Tui_dialogs.debug_copy_text entries) "Session ID: n/a");
  assert (
    Tui_dialogs.debug_footer_action ~new_designs:true ~copied:false
    = ("copy", "c"));
  assert (
    Tui_dialogs.debug_footer_action ~new_designs:false ~copied:true
    = ("✓ copied", "enter"));
  assert (
    Tui_dialogs.debug_step ~new_designs:true false (Tui_dialog.Char "c")
    = `Copy true);
  assert (
    Tui_dialogs.debug_step ~new_designs:false false Tui_dialog.Enter
    = `Copy true);
  (* DialogVariant *)
  let dialog =
    Tui_dialogs.variant_dialog ~current:"high" [ "default"; "low"; "high" ]
  in
  assert (dialog.Tui_dialog.title = "Select variant");
  assert (
    List.map
      (fun item -> item.Tui_dialog.value)
      (Tui_dialog.visible_options dialog)
    = [ "default"; "low"; "high" ]);
  assert (Tui_dialogs.variant_value "default" = None);
  assert (Tui_dialogs.variant_value "high" = Some "high");
  (* DialogSkill *)
  assert (Tui_dialogs.skill_empty_lines Tui_dialogs.Loading = [ "Loading skills…" ]);
  assert (
    Tui_dialogs.skill_empty_lines (Tui_dialogs.Failed "nope")
    = [
        "Could not load skills";
        "nope";
        "Close and reopen Skills to try again.";
      ]);
  assert (
    Tui_dialogs.skill_empty_lines (Tui_dialogs.Loaded [])
    = [ "No skills available" ]);
  let dialog =
    Tui_dialogs.skill_dialog
      (Tui_dialogs.Loaded
         [
           {
             Tui_dialogs.id = "s1";
             skill_name = "alpha";
             description = Some "  does\n things  ";
           };
           { Tui_dialogs.id = "s2"; skill_name = "b"; description = None };
         ])
  in
  assert (dialog.Tui_dialog.title = "Skills");
  (match Tui_dialog.visible_options dialog with
   | first :: second :: _ ->
       assert (first.Tui_dialog.title = "alpha");
       assert (first.Tui_dialog.description = Some "does things");
       assert (second.Tui_dialog.title = "b    ")
   | _ -> assert false);
  (* DialogMcp *)
  assert (
    Tui_dialogs.mcp_status_label ~loading:false (List.hd servers)
    = "Connected ✓");
  assert (
    Tui_dialogs.mcp_status_label ~loading:true (List.hd servers)
    = "Connecting …");
  assert (Tui_dialogs.mcp_toggle_title (Some (List.hd servers)) = "disconnect");
  assert (
    Tui_dialogs.mcp_toggle_title (Some (List.nth servers 1)) = "retry");
  assert (
    Tui_dialogs.mcp_toggle_title (Some (List.nth servers 3)) = "sign in");
  assert (Tui_dialogs.mcp_toggle_title None = "connect");
  (match Tui_dialogs.mcp_select servers "d" with
   | Tui_dialogs.Mcp_sign_in "int_d" -> ()
   | _ -> assert false);
  (match Tui_dialogs.mcp_select servers "b" with
   | Tui_dialogs.Mcp_detail _ -> ()
   | _ -> assert false);
  assert (Tui_dialogs.mcp_select servers "a" = Tui_dialogs.Mcp_nothing);
  let dialog = Tui_dialogs.mcp_dialog servers in
  assert (dialog.Tui_dialog.title = "MCP servers");
  assert (dialog.Tui_dialog.title_placeholder = "Search MCP servers");
  (* DialogConfig registry *)
  assert (List.length Tui_dialogs.settings = 37);
  let by_id id =
    List.find (fun s -> Tui_dialogs.setting_id s = id) Tui_dialogs.settings
  in
  assert ((by_id "theme.name").Tui_dialogs.opens_picker);
  assert (
    Tui_dialogs.setting_display None (by_id "theme.mode") = "system");
  assert (Tui_dialogs.setting_display None (by_id "animations") = "off");
  assert (
    Tui_dialogs.setting_display
      (Some (Tui_dialogs.SBool true))
      (by_id "animations")
    = "on");
  assert (
    Tui_dialogs.setting_display None (by_id "session.submit_scroll")
    = "jump to latest");
  assert (Tui_dialogs.setting_display None (by_id "scroll.speed") = "3.00");
  assert (Tui_dialogs.setting_display None (by_id "leader.timeout") = "2000 ms");
  assert (Tui_dialogs.setting_display None (by_id "attention.volume") = "40%");
  (* cycle wraps, step clamps *)
  assert (
    Tui_dialogs.setting_change None (by_id "theme.mode") 1
    = Some (Tui_dialogs.SString "dark"));
  assert (
    Tui_dialogs.setting_change
      (Some (Tui_dialogs.SString "system"))
      (by_id "theme.mode") (-1)
    = Some (Tui_dialogs.SString "light"));
  assert (
    Tui_dialogs.setting_change
      (Some (Tui_dialogs.SNumber 10.0))
      (by_id "scroll.speed") 1
    = None);
  assert (
    Tui_dialogs.setting_change None (by_id "scroll.speed") 1
    = Some (Tui_dialogs.SNumber 3.25));
  let dialog = Tui_dialogs.config_dialog ~stored:(fun _ -> None) () in
  assert (dialog.Tui_dialog.title = "Settings");
  assert (dialog.Tui_dialog.title_placeholder = "Search settings");
  assert (dialog.Tui_dialog.filter_threshold = 0.7);
  (* rename / usage *)
  assert (Tui_dialogs.rename_confirm "  hi  " = Some "hi");
  assert (Tui_dialogs.rename_confirm "   " = None);
  assert (Tui_dialogs.rename_error "x" = "Failed to rename session: x");
  assert (Tui_dialogs.usage_no_limits "GPT" = "No limits apply to GPT.");
  (* panel render *)
  let panel =
    Tui_dialogs.help_panel ~color_enabled:false "ctrl+p"
  in
  let lines = Tui_dialogs.render_panel_lines ~width:80 ~height:24 panel in
  assert (List.length lines = 24);
  let text = String.concat "\n" lines in
  assert (contains text "Help");
  assert (contains text "esc/enter");
  assert (contains text "Press ctrl+p to see all available actions");
  assert (contains text "ok");
  let panel =
    Tui_dialogs.status_panel ~color_enabled:false servers
  in
  let text =
    String.concat "\n"
      (Tui_dialogs.render_panel_lines ~width:80 ~height:24 panel)
  in
  assert (contains text "Status");
  assert (contains text "4 MCP servers");
  print_endline "test_tui_dialogs ok"
