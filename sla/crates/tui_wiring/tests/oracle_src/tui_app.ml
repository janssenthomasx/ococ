type dialog_kind = Palette | Models | Connect | Workspaces
                 | Other_dialog of string
let dialog_kind_s = function Palette -> "palette" | Models -> "models"
  | Connect -> "connect" | Workspaces -> "workspaces"
  | Other_dialog s -> "other:" ^ Twlog.esc s
type panel_kind = Diff | Other_panel of string
let panel_kind_s = function Diff -> "diff"
  | Other_panel s -> "other:" ^ Twlog.esc s
type action =
  | Continue | Exit | Submit of string | Shell_command of string
  | Command of string | Interrupt | Background
  | Permission_reply of Mini_service.permission_reply
  | Activate_session of string | Palette_session_lookup of string
  | Model_selected of string | Agent_selected of string
  | Theme_selected of string
  | Composer_select of Tui_sidebar.composer_tab_id * int
  | Composer_interrupt of Tui_sidebar.composer_tab_id * int
  | Open_editor of string | Connect_selected of string
  | Connect_prompt_warning
  | Connect_method_selected of string * string
  | Connect_key_submit of string * string
  | Connect_account_activate of string
  | Connect_account_rename of string * string
  | Connect_account_delete of string | Connect_oauth_open of string
  | Connect_oauth_copy of string
  | Connect_oauth_complete of string * string
  | Connect_form_answer of string * string * (string * Json.t) list
  | Variant_selected of string option | Mcp_selected of string
  | Skill_selected of string
  | Setting_changed of string * Tui_dialogs.setting_value
  | Setting_open_picker of string | Mcp_toggle of string
  | Mcp_sign_in of string | Debug_copy of string
  | Rename_submit of string * string | Session_delete of string
  | Session_pin_toggle of string | Session_all_projects of bool
  | Secret_submit of string * string | Secret_remove of string
  | Open_selected of Tui_screens.open_target
  | Open_new_worktree of string * string option
  | Workspace_selected of Worktree.selection | Workspace_new
  | Workspace_delete of string | Workspace_refresh
  | Workspace_move of string | Experiment_changed of string * bool
  | Stash_selected of string | Stash_delete of string
  | Update_action of Tui_screens.update_action
  | Shell_copy of Tui_screens.shell_copy * string
  | Error_copy of string | Error_investigate of string | Error_back
  | Toast_action of string | Open_url of string
  | Go_upsell_action of string | Go_connect_copy of string
  | Go_connect_open of string | Go_connect_cancel
  | Btw_copy of string | Copy_selection of string | Paste_clipboard
  | Goal_command of string
  | Execute_copy of Tui_screens.execute_copy * string
  | Alert_confirm
  | Export_confirm of Tui_screens.export_options * string
  | Export_result_copy of string | Export_result_close
  | Workspace_changes_choice of string | Workspace_changes_cancel
  | Terminal_input of string | Onboarding_dismiss
  | Sidebar_mcp_open_changed of bool
  | Sidebar_todo_open_changed of bool | Plugin_panel_close
let action_s = function
  | Continue -> "continue" | Exit -> "exit"
  | Submit s -> "submit:" ^ Twlog.esc s
  | Shell_command s -> "shell:" ^ Twlog.esc s
  | Command s -> "command:" ^ Twlog.esc s
  | Interrupt -> "interrupt" | Background -> "background"
  | Permission_reply r -> "permission_reply:" ^ Twlog.esc r.Mini_service.decision
      ^ ":" ^ Twlog.opt_s r.Mini_service.message
  | Activate_session s -> "activate:" ^ Twlog.esc s
  | Palette_session_lookup s -> "palette_lookup:" ^ Twlog.esc s
  | Model_selected s -> "model:" ^ Twlog.esc s
  | Agent_selected s -> "agent:" ^ Twlog.esc s
  | Theme_selected s -> "theme:" ^ Twlog.esc s
  | Composer_select (tab, i) -> "composer_select:"
      ^ Tui_sidebar.composer_tab_s tab ^ ":" ^ string_of_int i
  | Composer_interrupt (tab, i) -> "composer_interrupt:"
      ^ Tui_sidebar.composer_tab_s tab ^ ":" ^ string_of_int i
  | Open_editor s -> "open_editor:" ^ Twlog.esc s
  | Connect_selected s -> "connect_selected:" ^ Twlog.esc s
  | Connect_prompt_warning -> "connect_prompt_warning"
  | Connect_method_selected (a,b) -> "connect_method:" ^ Twlog.esc a ^ ":" ^ Twlog.esc b
  | Connect_key_submit (a,b) -> "connect_key:" ^ Twlog.esc a ^ ":" ^ Twlog.esc b
  | Connect_account_activate s -> "connect_acct_activate:" ^ Twlog.esc s
  | Connect_account_rename (a,b) -> "connect_acct_rename:" ^ Twlog.esc a ^ ":" ^ Twlog.esc b
  | Connect_account_delete s -> "connect_acct_delete:" ^ Twlog.esc s
  | Connect_oauth_open s -> "connect_oauth_open:" ^ Twlog.esc s
  | Connect_oauth_copy s -> "connect_oauth_copy:" ^ Twlog.esc s
  | Connect_oauth_complete (a,b) -> "connect_oauth_complete:" ^ Twlog.esc a ^ ":" ^ Twlog.esc b
  | Connect_form_answer (a,b,answers) -> "connect_form:" ^ Twlog.esc a ^ ":"
      ^ Twlog.esc b ^ ":[" ^ String.concat ";" (List.map (fun (k,v) ->
          Twlog.esc k ^ "=" ^ Twlog.esc (Json.to_string v)) answers) ^ "]"
  | Variant_selected v -> "variant:" ^ Twlog.opt_s v
  | Mcp_selected s -> "mcp_selected:" ^ Twlog.esc s
  | Skill_selected s -> "skill_selected:" ^ Twlog.esc s
  | Setting_changed (id, v) -> "setting:" ^ Twlog.esc id ^ "="
      ^ Tui_dialogs.setting_value_s v
  | Setting_open_picker s -> "setting_picker:" ^ Twlog.esc s
  | Mcp_toggle s -> "mcp_toggle:" ^ Twlog.esc s
  | Mcp_sign_in s -> "mcp_sign_in:" ^ Twlog.esc s
  | Debug_copy s -> "debug_copy:" ^ Twlog.esc s
  | Rename_submit (a,b) -> "rename:" ^ Twlog.esc a ^ ":" ^ Twlog.esc b
  | Session_delete s -> "session_delete:" ^ Twlog.esc s
  | Session_pin_toggle s -> "pin:" ^ Twlog.esc s
  | Session_all_projects b -> "all_projects:" ^ Twlog.bool_s b
  | Secret_submit (a,b) -> "secret_submit:" ^ Twlog.esc a ^ ":" ^ Twlog.esc b
  | Secret_remove s -> "secret_remove:" ^ Twlog.esc s
  | Open_selected t -> "open_selected:" ^ Tui_screens.open_target_s t
  | Open_new_worktree (a,b) -> "open_new_worktree:" ^ Twlog.esc a ^ ":" ^ Twlog.opt_s b
  | Workspace_selected sel -> "workspace_selected:" ^ Worktree.selection_s sel
  | Workspace_new -> "workspace_new"
  | Workspace_delete s -> "workspace_delete:" ^ Twlog.esc s
  | Workspace_refresh -> "workspace_refresh"
  | Workspace_move s -> "workspace_move:" ^ Twlog.esc s
  | Experiment_changed (id,b) -> "experiment:" ^ Twlog.esc id ^ ":" ^ Twlog.bool_s b
  | Stash_selected s -> "stash_selected:" ^ Twlog.esc s
  | Stash_delete s -> "stash_delete:" ^ Twlog.esc s
  | Update_action a -> "update:" ^ Tui_screens.update_action_s a
  | Shell_copy (_, s) -> "shell_copy:" ^ Twlog.esc s
  | Error_copy s -> "error_copy:" ^ Twlog.esc s
  | Error_investigate s -> "error_investigate:" ^ Twlog.esc s
  | Error_back -> "error_back"
  | Toast_action s -> "toast_action:" ^ Twlog.esc s
  | Open_url s -> "open_url:" ^ Twlog.esc s
  | Go_upsell_action s -> "go_upsell:" ^ Twlog.esc s
  | Go_connect_copy s -> "go_connect_copy:" ^ Twlog.esc s
  | Go_connect_open s -> "go_connect_open:" ^ Twlog.esc s
  | Go_connect_cancel -> "go_connect_cancel"
  | Btw_copy s -> "btw_copy:" ^ Twlog.esc s
  | Copy_selection s -> "copy_selection:" ^ Twlog.esc s
  | Paste_clipboard -> "paste_clipboard"
  | Goal_command s -> "goal_command:" ^ Twlog.esc s
  | Execute_copy (_, s) -> "execute_copy:" ^ Twlog.esc s
  | Alert_confirm -> "alert_confirm"
  | Export_confirm (o, a) -> "export_confirm:"
      ^ Tui_screens.export_options_s o ^ ":" ^ Twlog.esc a
  | Export_result_copy s -> "export_result_copy:" ^ Twlog.esc s
  | Export_result_close -> "export_result_close"
  | Workspace_changes_choice s -> "workspace_changes_choice:" ^ Twlog.esc s
  | Workspace_changes_cancel -> "workspace_changes_cancel"
  | Terminal_input s -> "terminal_input:" ^ Twlog.esc s
  | Onboarding_dismiss -> "onboarding_dismiss"
  | Sidebar_mcp_open_changed b -> "sidebar_mcp_open:" ^ Twlog.bool_s b
  | Sidebar_todo_open_changed b -> "sidebar_todo_open:" ^ Twlog.bool_s b
  | Plugin_panel_close -> "plugin_panel_close"
(* scripted action encoding: kind|arg1|arg2 (see harness mirror) *)
let parse_action (s : string) : action =
  let f i = Twlog.field s i in
  let opt i = if f i = "-" then None else Some (f i) in
  match f 0 with
  | "continue" -> Continue | "exit" -> Exit
  | "submit" -> Submit (f 1) | "shell" -> Shell_command (f 1)
  | "command" -> Command (f 1) | "interrupt" -> Interrupt
  | "background" -> Background
  | "permission_reply" -> Permission_reply
      { Mini_service.decision=f 1; message=opt 2 }
  | "activate" -> Activate_session (f 1)
  | "palette_lookup" -> Palette_session_lookup (f 1)
  | "model" -> Model_selected (f 1) | "agent" -> Agent_selected (f 1)
  | "theme" -> Theme_selected (f 1)
  | "composer_select" ->
      let tab = match f 1 with "shell" -> Tui_sidebar.Shell
        | "scripts" -> Tui_sidebar.Scripts
        | "terminals" -> Tui_sidebar.Terminals
        | _ -> Tui_sidebar.Subagents in
      Composer_select (tab, int_of_string (f 2))
  | "composer_interrupt" ->
      let tab = match f 1 with "shell" -> Tui_sidebar.Shell
        | "scripts" -> Tui_sidebar.Scripts
        | "terminals" -> Tui_sidebar.Terminals
        | _ -> Tui_sidebar.Subagents in
      Composer_interrupt (tab, int_of_string (f 2))
  | "open_editor" -> Open_editor (f 1)
  | "connect_selected" -> Connect_selected (f 1)
  | "connect_prompt_warning" -> Connect_prompt_warning
  | "connect_method" -> Connect_method_selected (f 1, f 2)
  | "connect_key" -> Connect_key_submit (f 1, f 2)
  | "connect_acct_activate" -> Connect_account_activate (f 1)
  | "connect_acct_rename" -> Connect_account_rename (f 1, f 2)
  | "connect_acct_delete" -> Connect_account_delete (f 1)
  | "connect_oauth_open" -> Connect_oauth_open (f 1)
  | "connect_oauth_copy" -> Connect_oauth_copy (f 1)
  | "connect_oauth_complete" -> Connect_oauth_complete (f 1, f 2)
  | "connect_form" -> Connect_form_answer (f 1, f 2, [(f 3, Json.String (f 4))])
  | "variant" -> Variant_selected (opt 1)
  | "mcp_selected" -> Mcp_selected (f 1)
  | "skill_selected" -> Skill_selected (f 1)
  | "setting" ->
      let value = if String.length (f 2) > 5 && String.sub (f 2) 0 5 = "bool:"
        then Tui_dialogs.SBool (String.sub (f 2) 5 (String.length (f 2) - 5) = "1")
        else Tui_dialogs.SString (f 2) in
      Setting_changed (f 1, value)
  | "setting_picker" -> Setting_open_picker (f 1)
  | "mcp_toggle" -> Mcp_toggle (f 1) | "mcp_sign_in" -> Mcp_sign_in (f 1)
  | "debug_copy" -> Debug_copy (f 1)
  | "rename" -> Rename_submit (f 1, f 2)
  | "session_delete" -> Session_delete (f 1)
  | "pin" -> Session_pin_toggle (f 1)
  | "all_projects" -> Session_all_projects (f 1 = "1")
  | "secret_submit" -> Secret_submit (f 1, f 2)
  | "secret_remove" -> Secret_remove (f 1)
  | "open_selected_session" -> Open_selected (Tui_screens.Open_session (f 1))
  | "open_selected_project" -> Open_selected (Tui_screens.Open_project (f 1))
  | "open_new_worktree" -> Open_new_worktree (f 1, opt 2)
  | "workspace_selected_new" ->
      Workspace_selected (Worktree.New { name=opt 1 })
  | "workspace_selected_dir" ->
      Workspace_selected (Worktree.Directory
        { directory=f 1; subdirectory=(f 2 = "1") })
  | "workspace_new" -> Workspace_new
  | "workspace_delete" -> Workspace_delete (f 1)
  | "workspace_refresh" -> Workspace_refresh
  | "workspace_move" -> Workspace_move (f 1)
  | "experiment" -> Experiment_changed (f 1, f 2 = "1")
  | "stash_selected" -> Stash_selected (f 1)
  | "stash_delete" -> Stash_delete (f 1)
  | "update" -> Update_action (match f 1 with
      | "dismiss" -> Tui_screens.Update_dismiss
      | "later" -> Tui_screens.Update_later
      | _ -> Tui_screens.Update_install)
  | "shell_copy" -> Shell_copy (Tui_screens.Shell_copy_all, f 1)
  | "error_copy" -> Error_copy (f 1)
  | "error_investigate" -> Error_investigate (f 1)
  | "error_back" -> Error_back | "toast_action" -> Toast_action (f 1)
  | "open_url" -> Open_url (f 1) | "go_upsell" -> Go_upsell_action (f 1)
  | "go_connect_copy" -> Go_connect_copy (f 1)
  | "go_connect_open" -> Go_connect_open (f 1)
  | "go_connect_cancel" -> Go_connect_cancel
  | "btw_copy" -> Btw_copy (f 1) | "copy_selection" -> Copy_selection (f 1)
  | "paste_clipboard" -> Paste_clipboard
  | "goal_command" -> Goal_command (f 1)
  | "execute_copy" -> Execute_copy (Tui_screens.Execute_copy_all, f 1)
  | "alert_confirm" -> Alert_confirm
  | "export_confirm" ->
      Export_confirm
        ({ Tui_screens.export_format =
             (if f 1 = "json" then Tui_screens.Export_json
              else Tui_screens.Export_markdown);
           export_thinking=(f 2 = "1"); export_tools=(f 3 = "1");
           export_sanitize=(f 4 = "1");
           export_location =
             (if f 5 = "project" then Tui_screens.Export_project
              else Tui_screens.Export_temp) }, f 6)
  | "export_result_copy" -> Export_result_copy (f 1)
  | "export_result_close" -> Export_result_close
  | "workspace_changes_choice" -> Workspace_changes_choice (f 1)
  | "workspace_changes_cancel" -> Workspace_changes_cancel
  | "terminal_input" -> Terminal_input (f 1)
  | "onboarding_dismiss" -> Onboarding_dismiss
  | "sidebar_mcp_open" -> Sidebar_mcp_open_changed (f 1 = "1")
  | "sidebar_todo_open" -> Sidebar_todo_open_changed (f 1 = "1")
  | "plugin_panel_close" -> Plugin_panel_close
  | _ -> Continue
type pending_prompt = { text:string; delivery:string }
let pending_prompt_s p = Twlog.esc p.text ^ ":" ^ Twlog.esc p.delivery
type composer = { entry_ids:(Tui_sidebar.composer_tab_id * string list) list }
type app_face = Tui_live.app_face
type live_face = Tui_live.live
type state = { version:int; width:int; height:int;
  sidebar:Tui_sidebar.sidebar; tabs:Tui_sidebar.tabs;
  candidates:Tui_input.candidates; commands:Tui_dialog.command list;
  models:Tui_dialog.model_entry list;
  agents:(string * string option) list;
  agent_colors:(string * string option) list;
  sessions:Tui_dialog.session_entry list;
  session_all_projects:bool; session_pinned:string list;
  session_tabs_enabled:bool; integrations:Connect.integration list;
  mcp_servers:Tui_dialogs.mcp_server list; plugin_failed:int;
  skills:Tui_dialogs.skill_load;
  settings_stored:Tui_dialogs.setting -> Tui_dialogs.setting_value option;
  usage_lines:string list; usage_view:Tui_dialogs.usage_view;
  debug_entries:Tui_dialogs.debug_entry list; screens:Tui_screens.data;
  variants:string list; variant_current:string option;
  model_variants:(string * string list) list;
  themes:Tui_themes.registry; theme_name:string;
  theme_mode:Tui_theme.mode; live:live_face; input:Tui_input.t;
  dialog:(dialog_kind * Tui_dialog.t) option;
  panel:(panel_kind * string) option; connect_view:string option;
  terminal_active:bool; model_discover_until:float option;
  composer:composer; workspace_removing:string option;
  workspace_to_delete:string option; workspace_recovery:bool;
  toast:string option; goal:Tui_screens.goal_view option;
  form_prompt:Form_present.view option; form_owner:string option;
  permission_owner:string option; terminal_title:string option;
  terminal_entries:(string * string) list; export_path:string option;
  go_upsell_reset:string option; plugin_checking:bool;
  plugin_updating:string list }
let state_s s =
  Printf.sprintf
    "v=%d %dx%d session=%s input=[%s] dialog=%s panel=%s connect=%s terminal=%s discover=%s sidebar=[%s] tabs=[%s] models=[%s] screens=[%s] toast=%s goal=%s composer=[%s] ws_removing=%s ws_delete=%s ws_recovery=%s form=%s form_owner=%s perm_owner=%s variants=[%s] variant_cur=%s theme=%s/%s plugin_failed=%d checking=%s updating=[%s]"
    s.version s.width s.height
    (Twlog.esc s.live.app.tui.Tui.session.Session.id)
    (Tui_input.input_s s.input)
    (match s.dialog with
     | Some (kind, d) -> dialog_kind_s kind ^ ":[" ^ Tui_dialog.dialog_s d ^ "]"
     | None -> "-")
    (match s.panel with
     | Some (kind, detail) -> panel_kind_s kind ^ ":" ^ Twlog.esc detail
     | None -> "-")
    (Twlog.opt_s s.connect_view) (Twlog.bool_s s.terminal_active)
    (match s.model_discover_until with
     | Some f -> Twlog.float_bits f | None -> "-")
    (Tui_sidebar.sidebar_s s.sidebar) (Tui_sidebar.tabs_s s.tabs)
    (String.concat ";" (List.map Tui_dialog.model_entry_s s.models))
    (Tui_screens.data_s s.screens) (Twlog.opt_s s.toast)
    (match s.goal with Some g -> Tui_screens.goal_view_s g | None -> "-")
    (String.concat ";" (List.map (fun (tab, ids) ->
       Tui_sidebar.composer_tab_s tab ^ "=[" ^ Twlog.list_s ids ^ "]")
       s.composer.entry_ids))
    (Twlog.opt_s s.workspace_removing) (Twlog.opt_s s.workspace_to_delete)
    (Twlog.bool_s s.workspace_recovery)
    (match s.form_prompt with
     | Some v -> Form_present.view_s v | None -> "-")
    (Twlog.opt_s s.form_owner) (Twlog.opt_s s.permission_owner)
    (Twlog.list_s s.variants) (Twlog.opt_s s.variant_current)
    (Twlog.esc s.theme_name) (Tui_theme.mode_s s.theme_mode)
    s.plugin_failed (Twlog.bool_s s.plugin_checking)
    (Twlog.list_s s.plugin_updating)
let bump s = { s with version = s.version + 1 }
let tui s =
  Twlog.logf "tui_app.tui state_v=%d -> %s" s.version
    (Tui.t_s s.live.app.tui);
  s.live.app.tui
let width s = Twlog.logf "tui_app.width -> %d" s.width; s.width
let height s = Twlog.logf "tui_app.height -> %d" s.height; s.height
let create ?width ?height ~sidebar ~tabs ~candidates ~commands ~models
    ~agents ~agent_colors ~sessions ~session_all_projects
    ~session_pinned ~session_tabs_enabled ~integrations ~mcp_servers
    ~plugin_failed ~skills ~settings_stored ~usage_lines ~usage_view
    ~debug_entries ~screens ~variants ?variant_current ~model_variants
    ~themes ~theme_name ~theme_mode tui_value =
  let s = { version=0; width=Option.value width ~default:80;
    height=Option.value height ~default:24; sidebar; tabs; candidates;
    commands; models; agents; agent_colors; sessions;
    session_all_projects; session_pinned; session_tabs_enabled;
    integrations; mcp_servers; plugin_failed; skills; settings_stored;
    usage_lines; usage_view; debug_entries; screens; variants;
    variant_current; model_variants; themes; theme_name; theme_mode;
    live={ app={ tui=tui_value }; awaiting=false };
    input={ Tui_input.text=""; cursor=0; anchor=None;
            width=Option.value width ~default:80; mode=Tui_input.Normal;
            pasted=[]; mentions=[] };
    dialog=None; panel=None; connect_view=None; terminal_active=false;
    model_discover_until=None; composer={ entry_ids=[] };
    workspace_removing=None; workspace_to_delete=None;
    workspace_recovery=false; toast=None; goal=None; form_prompt=None;
    form_owner=None; permission_owner=None; terminal_title=None;
    terminal_entries=[]; export_path=None; go_upsell_reset=None;
    plugin_checking=false; plugin_updating=[] } in
  Twlog.logf "tui_app.create %s tui=[%s] candidates=[%s] commands=[%s] agents=[%s] agent_colors=[%s] sessions=[%s] all_projects=%s pinned=[%s] tabs_enabled=%s integrations=[%s] mcp=[%s] skills=%s usage_lines=[%s] usage_view=%s debug=[%s] model_variants=[%s] themes=%s"
    (state_s s) (Tui.t_s tui_value) (Tui_input.candidates_s candidates)
    (String.concat ";" (List.map Tui_dialog.command_s commands))
    (String.concat ";" (List.map (fun (id,d) ->
       Twlog.esc id ^ "=" ^ Twlog.opt_s d) agents))
    (String.concat ";" (List.map (fun (id,d) ->
       Twlog.esc id ^ "=" ^ Twlog.opt_s d) agent_colors))
    (String.concat ";" (List.map Tui_dialog.session_entry_s sessions))
    (Twlog.bool_s session_all_projects) (Twlog.list_s session_pinned)
    (Twlog.bool_s session_tabs_enabled)
    (String.concat ";" (List.map (fun (i:Connect.integration) ->
       Twlog.esc i.id ^ ":" ^ Twlog.esc i.name) integrations))
    (String.concat ";" (List.map Tui_dialogs.mcp_server_s mcp_servers))
    (Tui_dialogs.skill_load_s skills) (Twlog.list_s usage_lines)
    (Tui_dialogs.usage_view_s usage_view)
    (String.concat ";" (List.map Tui_dialogs.debug_entry_s debug_entries))
    (String.concat ";" (List.map (fun (k,vs) ->
       Twlog.esc k ^ "=[" ^ Twlog.list_s vs ^ "]") model_variants))
    (Tui_themes.registry_s themes);
  s

let set_pending_hooks ~admit ~update =
  ignore admit; ignore update;
  Twlog.logf "tui_app.set_pending_hooks"
let console_log line =
  Twlog.logf "tui_app.console_log line=%s" (Twlog.esc line)
let console_is_open () =
  let r = Twlog.get_flag "console_open" in
  Twlog.logf "tui_app.console_is_open -> %s" (Twlog.bool_s r); r
let debug_fps_is_enabled () =
  let r = Twlog.get_flag "debug_fps" in
  Twlog.logf "tui_app.debug_fps_is_enabled -> %s" (Twlog.bool_s r); r
let set_frame_stats ~fps ~frame_ms =
  Twlog.logf "tui_app.set_frame_stats fps=%s frame_ms=%s"
    (Twlog.float_bits fps) (Twlog.float_bits frame_ms)
let image_of_state s =
  let result = Printf.sprintf "image:v%d:%dx%d" s.version s.width s.height in
  Twlog.logf "tui_app.image_of_state v=%d -> %s" s.version (Twlog.esc result);
  result
let cursor_of_state s =
  let result =
    match Twlog.pop "cursor" with
    | Some "-" -> None
    | Some script ->
        (match String.split_on_char ',' script with
         | [x; y] -> Some (int_of_string x, int_of_string y)
         | _ -> Some (s.input.Tui_input.cursor, s.height - 1))
    | None -> Some (s.input.Tui_input.cursor, s.height - 1) in
  Twlog.logf "tui_app.cursor_of_state v=%d -> %s" s.version
    (match result with Some (x,y) -> Printf.sprintf "%d,%d" x y | None -> "-");
  result
let cursor_style_param s =
  let result =
    match Twlog.pop "cursor_style" with
    | Some "-" -> None
    | Some script -> Some (int_of_string script)
    | None -> None in
  Twlog.logf "tui_app.cursor_style_param v=%d -> %s" s.version
    (Twlog.int_opt_s result);
  result
let graphics_overlay s =
  let result =
    match Twlog.pop "graphics" with
    | Some "-" -> None
    | Some script -> Some script
    | None -> None in
  Twlog.logf "tui_app.graphics_overlay v=%d -> %s" s.version
    (Twlog.opt_s result);
  result
let render_lines_result : string list ref = ref []
let render_lines ~color ~width ~height s =
  Twlog.logf "tui_app.render_lines color=%s %dx%d v=%d -> [%s]"
    (Twlog.bool_s color) width height s.version
    (Twlog.list_s !render_lines_result);
  !render_lines_result
let with_state_lock f =
  Twlog.logf "tui_app.with_state_lock enter";
  let result = f () in
  Twlog.logf "tui_app.with_state_lock exit";
  result
let begin_terminal_ask () = Twlog.logf "tui_app.begin_terminal_ask"
let end_terminal_ask () = Twlog.logf "tui_app.end_terminal_ask"
let messages_table : Tui_feature.message_face list ref = ref []
let message_by_id s id =
  ignore s;
  let result = List.find_opt
    (fun (m:Tui_feature.message_face) -> m.id = id) !messages_table in
  Twlog.logf "tui_app.message_by_id id=%s -> %s" (Twlog.esc id)
    (match result with Some m -> Twlog.esc m.id | None -> "-");
  result
let event_key_string (event : Notty.Unescape.event) =
  let result = match event with
    | `Key (`Tab, [`Shift]) -> Some "shift+tab"
    | `Key (`Enter, _) -> Some "enter"
    | `Key (`Escape, _) -> Some "escape"
    | `Key (`Tab, _) -> Some "tab"
    | `Key (`Uchar u, _) ->
        let cp = Uchar.to_int u in
        if cp < 128 then Some (String.make 1 (Char.chr cp))
        else Some (Printf.sprintf "<u%d>" cp)
    | `Key (`ASCII c, [`Ctrl]) -> Some ("ctrl+" ^ String.make 1 c)
    | `Key (`ASCII c, []) -> Some (String.make 1 c)
    | _ -> None in
  Twlog.logf "tui_app.event_key_string event=%s -> %s"
    (Tui_notty.event_s (event :> Tui_notty.term_event))
    (Twlog.opt_s result);
  result
let plugin_slot_input s =
  let result = { Tui_plugin_js.session_id =
                   s.live.app.tui.Tui.session.Session.id;
                 width=s.width } in
  Twlog.logf "tui_app.plugin_slot_input v=%d -> %s" s.version
    (Tui_plugin_js.slot_input_s result);
  result
let goal_command_hook :
    (session_id:string -> text:string -> files:string list ->
     mentions:string list -> delivery:[ `Steer | `Queue ] ->
     (unit, string) result) option ref = ref None
type layout = { tabs_horizontal:bool; content_width:int; tabs_width:int }
let layout_of ~width s =
  ignore s;
  let content =
    let v = Twlog.get_counter "layout_content_width" in
    if v = 0 then width else v in
  let result = { tabs_horizontal=Twlog.get_flag "layout_tabs_horizontal";
                 content_width=content;
                 tabs_width=Twlog.get_counter "layout_tabs_width" } in
  Twlog.logf "tui_app.layout_of width=%d -> horizontal=%s content=%d tabs=%d"
    width (Twlog.bool_s result.tabs_horizontal) result.content_width
    result.tabs_width;
  result

let log_set name s detail =
  Twlog.logf "tui_app.%s %s -> v=%d" name detail s.version
let set_models s models =
  let s = bump { s with models } in
  log_set "set_models" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map Tui_dialog.model_entry_s models))); s
let set_agents s agents =
  let s = bump { s with agents } in
  log_set "set_agents" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map (fun (id,d) ->
       Twlog.esc id ^ "=" ^ Twlog.opt_s d) agents))); s
let set_agent_colors s agent_colors =
  let s = bump { s with agent_colors } in
  log_set "set_agent_colors" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map (fun (id,d) ->
       Twlog.esc id ^ "=" ^ Twlog.opt_s d) agent_colors))); s
let set_sessions s sessions =
  let s = bump { s with sessions } in
  log_set "set_sessions" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map Tui_dialog.session_entry_s sessions))); s
let set_session_prefs s ~pinned ~tabs_enabled =
  let s = bump { s with session_pinned=pinned;
                        session_tabs_enabled=tabs_enabled } in
  log_set "set_session_prefs" s (Printf.sprintf "pinned=[%s] tabs=%s"
    (Twlog.list_s pinned) (Twlog.bool_s tabs_enabled)); s
let set_candidates s candidates =
  let s = bump { s with candidates } in
  log_set "set_candidates" s (Tui_input.candidates_s candidates); s
let set_commands s commands =
  let s = bump { s with commands } in
  log_set "set_commands" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map Tui_dialog.command_s commands))); s
let set_themes s themes =
  let s = bump { s with themes } in
  log_set "set_themes" s (Tui_themes.registry_s themes); s
let set_screens s screens =
  let s = bump { s with screens } in
  log_set "set_screens" s (Tui_screens.data_s screens); s
let set_usage_lines s usage_lines =
  let s = bump { s with usage_lines } in
  log_set "set_usage_lines" s (Printf.sprintf "[%s]"
    (Twlog.list_s usage_lines)); s
let set_usage_view s usage_view =
  let s = bump { s with usage_view } in
  log_set "set_usage_view" s (Tui_dialogs.usage_view_s usage_view); s
let set_settings_stored s settings_stored =
  let s = bump { s with settings_stored } in
  log_set "set_settings_stored" s ""; s
let set_integrations s integrations =
  let s = bump { s with integrations } in
  log_set "set_integrations" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map (fun (i:Connect.integration) ->
       Twlog.esc i.id ^ ":" ^ Twlog.esc i.name) integrations))); s
let set_mcp_servers s mcp_servers =
  let s = bump { s with mcp_servers } in
  log_set "set_mcp_servers" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map Tui_dialogs.mcp_server_s mcp_servers))); s
let set_plugin_failed s plugin_failed =
  let s = bump { s with plugin_failed } in
  log_set "set_plugin_failed" s (string_of_int plugin_failed); s
let set_skills s skills =
  let s = bump { s with skills } in
  log_set "set_skills" s (Tui_dialogs.skill_load_s skills); s
let set_debug_entries s debug_entries =
  let s = bump { s with debug_entries } in
  log_set "set_debug_entries" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map Tui_dialogs.debug_entry_s debug_entries))); s
let set_goal s goal =
  let s = bump { s with goal } in
  log_set "set_goal" s (match goal with
    | Some g -> Tui_screens.goal_view_s g | None -> "-"); s
let set_variants s variants variant_current =
  let s = bump { s with variants; variant_current } in
  log_set "set_variants" s (Printf.sprintf "[%s] current=%s"
    (Twlog.list_s variants) (Twlog.opt_s variant_current)); s
let set_model_labels s ~provider ~model ~model_label ~provider_label
    ~context_limit =
  let tui = { s.live.app.tui with Tui.provider; model;
              model_label=Some model_label;
              provider_label=Some provider_label; context_limit } in
  let s = bump { s with live={ s.live with app={ tui } } } in
  log_set "set_model_labels" s
    (Printf.sprintf "provider=%s model=%s model_label=%s provider_label=%s ctx=%s"
       (Twlog.esc provider) (Twlog.esc model) (Twlog.esc model_label)
       (Twlog.esc provider_label) (Twlog.int_opt_s context_limit)); s
let set_toast s toast =
  let s = bump { s with toast } in
  log_set "set_toast" s (Twlog.opt_s toast); s
let show_toast s toast =
  let s = bump { s with toast=Some toast.Tui_screens.message } in
  log_set "show_toast" s (Tui_screens.toast_s toast); s
let switch_session s session =
  let tui = { s.live.app.tui with Tui.session } in
  let s = bump { s with live={ s.live with app={ tui } } } in
  log_set "switch_session" s (Twlog.esc session.Session.id); s
let make_dialog kind s =
  let title = dialog_kind_s kind in
  { Tui_dialog.filter=""; selected=0;
    options=[ { Tui_dialog.value="opt1"; title="Option One";
                description=None; footer=None; category=None;
                disabled=false; current=false };
              { Tui_dialog.value="opt2"; title="Option Two";
                description=None; footer=None; category=None;
                disabled=false; current=false } ];
    size=Tui_dialog.Medium; centered=false; title;
    title_placeholder=""; description=None; render_filter=true;
    hide_list=false; buttons=[]; skip_filter=false; footer_actions=[];
    current=None; kind=Tui_dialog.Commands;
    theme_name=s.theme_name; color_enabled=true }
let open_dialog s kind =
  let dialog = make_dialog kind s in
  let s = bump { s with dialog=Some (kind, dialog) } in
  log_set "open_dialog" s (dialog_kind_s kind); s
let reopen_dialog s kind =
  let dialog = make_dialog kind s in
  let s = bump { s with dialog=Some (kind, dialog) } in
  log_set "reopen_dialog" s (dialog_kind_s kind); s
let rebuild_palette_dialog s =
  let dialog = make_dialog Palette s in
  let s = bump { s with dialog=Some (Palette, dialog) } in
  log_set "rebuild_palette_dialog" s ""; s
let close_dialog s =
  let s = bump { s with dialog=None } in
  log_set "close_dialog" s ""; s
let open_panel s kind =
  let s = bump { s with panel=Some (kind, "panel") } in
  log_set "open_panel" s (panel_kind_s kind); s
let open_plugin_dialog s dialog =
  let s = bump { s with dialog=Some (Other_dialog "plugin", dialog) } in
  log_set "open_plugin_dialog" s (Tui_dialog.dialog_s dialog); s
let close_plugin_dialog s =
  let s = bump { s with dialog=None } in
  log_set "close_plugin_dialog" s ""; s
let apply_palette_lookup s id entry =
  let s = bump s in
  log_set "apply_palette_lookup" s (Printf.sprintf "id=%s entry=%s"
    (Twlog.esc id)
    (match entry with Some e -> Tui_dialog.session_entry_s e | None -> "-")); s
let apply_plugin_slots s texts events =
  let screens = { s.screens with Tui_screens.plugin_slot_texts=texts } in
  let s = bump { s with screens } in
  log_set "apply_plugin_slots" s (Printf.sprintf "texts=[%s] events=[%s]"
    (String.concat ";" (List.map (fun (a,b,c) ->
       Twlog.esc a^"/"^Twlog.esc b^"/"^Twlog.esc c) texts))
    (String.concat ";" (List.map Tui_plugin_js.panel_event_s events))); s
let apply_clipboard s content =
  let s = bump { s with input={ s.input with
    Tui_input.text=content.Prompt_attach.text;
    cursor=String.length content.Prompt_attach.text } } in
  log_set "apply_clipboard" s (Twlog.esc content.Prompt_attach.text);
  (s, Continue)
let apply_goal_changed s =
  match Twlog.pop "goal_changed" with
  | Some "1" ->
      let s = bump s in
      Twlog.logf "tui_app.apply_goal_changed -> changed v=%d" s.version; s
  | _ ->
      Twlog.logf "tui_app.apply_goal_changed -> same v=%d" s.version; s
let queue_submitted s text =
  let s = bump s in
  log_set "queue_submitted" s (Twlog.esc text); s
let set_permission_owner s owner =
  let s = bump { s with permission_owner=owner } in
  log_set "set_permission_owner" s (Twlog.opt_s owner); s
let set_form_prompt s view =
  let s = bump { s with form_prompt=view } in
  log_set "set_form_prompt" s (match view with
    | Some v -> Form_present.view_s v | None -> "-"); s
let set_form_owner s owner =
  let s = bump { s with form_owner=owner } in
  log_set "set_form_owner" s (Twlog.opt_s owner); s
let form_prompt_of s =
  Twlog.logf "tui_app.form_prompt_of -> %s"
    (match s.form_prompt with Some v -> Form_present.view_s v | None -> "-");
  s.form_prompt
let fork_settled s session ~restored_prompt =
  let tui = { s.live.app.tui with Tui.session } in
  let input = match restored_prompt with
    | Some text -> { s.input with Tui_input.text;
                     cursor=String.length text }
    | None -> s.input in
  let s = bump { s with live={ s.live with app={ tui } }; input } in
  log_set "fork_settled" s (Printf.sprintf "session=%s restored=%s"
    (Twlog.esc session.Session.id) (Twlog.opt_s restored_prompt)); s
let fork_failed s message =
  let s = bump { s with toast=Some message } in
  log_set "fork_failed" s (Twlog.esc message); s
let revert_settled s ~restored_prompt =
  let input = match restored_prompt with
    | Some text -> { s.input with Tui_input.text;
                     cursor=String.length text }
    | None -> s.input in
  let s = bump { s with input } in
  log_set "revert_settled" s (Twlog.opt_s restored_prompt); s
let mcp_settled s name =
  let s = bump s in log_set "mcp_settled" s (Twlog.esc name); s
let plugin_toggle_revert s id =
  let s = bump s in log_set "plugin_toggle_revert" s (Twlog.esc id); s
let set_plugin_checking s checking =
  let s = bump { s with plugin_checking=checking } in
  log_set "set_plugin_checking" s (Twlog.bool_s checking); s
let set_plugin_updating s updating =
  let s = bump { s with plugin_updating=updating } in
  log_set "set_plugin_updating" s (Printf.sprintf "[%s]"
    (Twlog.list_s updating)); s
let open_terminal_pane s ~title ~cols ~rows =
  let s = bump { s with terminal_active=true; terminal_title=Some title;
                        width=cols; height=rows } in
  log_set "open_terminal_pane" s (Printf.sprintf "title=%s %dx%d"
    (Twlog.esc title) cols rows); s
let set_terminal_entries s entries =
  let s = bump { s with terminal_entries=entries } in
  log_set "set_terminal_entries" s (Printf.sprintf "[%s]"
    (String.concat ";" (List.map (fun (a,b) ->
       Twlog.esc a^":"^Twlog.esc b) entries))); s
let set_terminal_failure s message =
  let s = bump { s with toast=Some message } in
  log_set "set_terminal_failure" s (Twlog.esc message); s
let feed_terminal s output =
  let s = bump s in log_set "feed_terminal" s (Twlog.esc output); s
let drain_terminal_responses s =
  let result = Twlog.pop_or "terminal_responses" "" in
  Twlog.logf "tui_app.drain_terminal_responses v=%d -> %s" s.version
    (Twlog.esc result);
  result
let open_export_result s path =
  let s = bump { s with export_path=Some path } in
  log_set "open_export_result" s (Twlog.esc path); s
let open_go_upsell ?reset s =
  let s = bump { s with go_upsell_reset=reset } in
  log_set "open_go_upsell" s (Twlog.opt_s reset); s
let diff_base_timeout s =
  let result =
    match Twlog.pop "diff_base_timeout" with
    | Some "-" -> None
    | Some script -> Some (float_of_string script)
    | None -> None in
  Twlog.logf "tui_app.diff_base_timeout v=%d -> %s" s.version
    (match result with Some f -> Twlog.float_bits f | None -> "-");
  result
let animation_active s =
  let r = Twlog.get_flag "animation_active" in
  Twlog.logf "tui_app.animation_active v=%d -> %s" s.version
    (Twlog.bool_s r); r
let toast_active s =
  let r = s.toast <> None || Twlog.get_flag "toast_active" in
  Twlog.logf "tui_app.toast_active v=%d -> %s" s.version (Twlog.bool_s r); r
let drive_running id =
  let r =
    match Twlog.pop "drive_running" with Some "1" -> true | _ -> false in
  Twlog.logf "tui_app.drive_running id=%s -> %s" (Twlog.esc id)
    (Twlog.bool_s r); r
let form_lines ~color ~width s view =
  let count =
    let v = Twlog.get_counter "form_lines_count" in
    if v = 0 then 3 else v in
  let result = List.init count (fun i -> Printf.sprintf "form-line-%d" i) in
  Twlog.logf "tui_app.form_lines color=%s width=%d v=%d view=%s -> %d lines"
    (Twlog.bool_s color) width s.version (Form_present.view_s view) count;
  result
let form_mouse_step s kind ~x ~y =
  let kind_s = match kind with
    | `Press `Left -> "press_left" | `Press `Middle -> "press_middle"
    | `Press `Right -> "press_right" | `Drag -> "drag"
    | `Release -> "release" | `Scroll `Up -> "scroll_up"
    | `Scroll `Down -> "scroll_down" in
  let script = Twlog.pop_or "form_mouse" "-" in
  let outcome =
    if script = "cancelled" then Some Form_present.Cancelled
    else if String.length script > 10
            && String.sub script 0 10 = "submitted:"
    then Some (Form_present.Submitted
                 [String.sub script 10 (String.length script - 10)])
    else None in
  let s = bump s in
  Twlog.logf "tui_app.form_mouse_step kind=%s x=%d y=%d -> v=%d outcome=%s"
    kind_s x y s.version
    (match outcome with Some o -> Form_present.outcome_s o | None -> "-");
  (s, outcome)
let form_navigation_key s event =
  let result =
    match Twlog.pop "form_nav" with Some "1" -> true | _ -> false in
  Twlog.logf "tui_app.form_navigation_key v=%d event=%s -> %s" s.version
    (Tui_notty.event_s (event :> Tui_notty.term_event))
    (Twlog.bool_s result);
  result

let sessions_table : Session.t list ref = ref []
let apply_patch s code arg1 arg2 =
  match code with
  | "0" | "" -> s
  | "input" ->
      bump { s with input={ s.input with Tui_input.text=arg1;
                            cursor=String.length arg1 } }
  | "input_full" ->
      bump { s with input={ Tui_input.text=arg1;
                            cursor=String.length arg1; anchor=None;
                            width=s.input.Tui_input.width;
                            mode=(if arg2 = "shell" then Tui_input.Shell_mode
                                  else Tui_input.Normal);
                            pasted=(if arg2 = "pasted" then ["paste1"] else []);
                            mentions=(if arg2 = "mentions" then ["@x"] else []) } }
  | "dialog" ->
      let kind = match arg1 with
        | "palette" -> Palette | "models" -> Models
        | "connect" -> Connect | "workspaces" -> Workspaces
        | other -> Other_dialog other in
      let dialog = make_dialog kind s in
      let dialog =
        if arg2 = "" then dialog
        else { dialog with Tui_dialog.filter=arg2; selected=1 } in
      bump { s with dialog=Some (kind, dialog) }
  | "dialog_none" -> bump { s with dialog=None }
  | "panel" ->
      let kind = if arg1 = "diff" then Diff else Other_panel arg1 in
      bump { s with panel=Some (kind, arg2) }
  | "panel_none" -> bump { s with panel=None }
  | "terminal" -> bump { s with terminal_active=(arg1 = "1") }
  | "discover" ->
      bump { s with model_discover_until=
               (if arg1 = "-" then None else Some (float_of_string arg1)) }
  | "composer" ->
      bump { s with composer={ entry_ids=[
        (Tui_sidebar.Subagents, ["s2"; "s3"]);
        (Tui_sidebar.Shell, ["job1"]);
        (Tui_sidebar.Scripts, ["job2"]);
        (Tui_sidebar.Terminals, ["t1"]) ] } }
  | "connect_view" ->
      bump { s with connect_view=(if arg1 = "-" then None else Some arg1) }
  | "session" ->
      (match List.find_opt (fun sess -> sess.Session.id = arg1)
               !sessions_table with
       | Some session ->
           let tui = { s.live.app.tui with Tui.session } in
           bump { s with live={ s.live with app={ tui } } }
       | None -> bump s)
  | "session_title" ->
      s.live.app.tui.Tui.session.Session.title <-
        (if arg1 = "-" then None else Some arg1);
      bump s
  | "sidebar_title" ->
      bump { s with sidebar={ s.sidebar with
               Tui_sidebar.title=arg1 } }
  | "slot_texts" ->
      let texts = if arg1 = "-" then [] else [("slot", arg1, arg2)] in
      bump { s with screens={ s.screens with
               Tui_screens.plugin_slot_texts=texts } }
  | "history_error" ->
      let session = s.live.app.tui.Tui.session in
      session.Session.history <-
        [ Message.Assistant
            { tokens=None; cost=None;
              model={ Message.providerID="p"; id="m" }; content=[];
              error=Some { Message.type_=arg1;
                           retryAfterMs=
                             (if arg2 = "-" then None
                              else Some (int_of_string arg2)) };
              id="msg-err" } ];
      bump s
  | "history_user" ->
      let session = s.live.app.tui.Tui.session in
      session.Session.history <-
        session.Session.history
        @ [ Message.User { text=arg1; id="msg-user" } ];
      bump s
  | "resize" ->
      bump { s with width=int_of_string arg1; height=int_of_string arg2;
             input={ s.input with Tui_input.width=int_of_string arg1 } }
  | "awaiting" -> bump { s with live={ s.live with awaiting=(arg1 = "1") } }
  | "goal" ->
      bump { s with goal=(if arg1 = "-" then None
                           else Some { Tui_screens.text=arg1; status=arg2 }) }
  | "workspace" ->
      bump { s with workspace_removing=Some arg1;
                    workspace_to_delete=Some arg2;
                    workspace_recovery=true }
  | "toast" -> bump { s with toast=(if arg1 = "-" then None else Some arg1) }
  | "same" -> s
  | _ -> bump s
let parse_script_entry entry =
  (* patch|arg1|arg2|action-encoding *)
  let fields = Twlog.fields entry in
  let get i = match List.nth_opt fields i with Some v -> v | None -> "" in
  let action_fields =
    let rec drop n = function
      | [] -> [] | _ :: rest when n > 0 -> drop (n-1) rest
      | l -> l in
    drop 3 fields in
  (get 0, get 1, get 2, String.concat "|" action_fields)
let step_term_event s event =
  let entry = Twlog.pop_or "step" "0|||continue" in
  let patch, arg1, arg2, action_enc = parse_script_entry entry in
  let action = parse_action action_enc in
  let next =
    if patch = "same" then s
    else bump (apply_patch s patch arg1 arg2) in
  Twlog.logf "tui_app.step_term_event v=%d event=%s patch=%s/%s/%s -> v=%d action=%s"
    s.version (Tui_notty.event_s event) (Twlog.esc patch) (Twlog.esc arg1)
    (Twlog.esc arg2) next.version (action_s action);
  (next, action)
let submit_prompt s text =
  let entry = Twlog.pop_or "submit" "0|||continue" in
  let patch, arg1, arg2, action_enc = parse_script_entry entry in
  let action = parse_action action_enc in
  let next = bump (apply_patch s patch arg1 arg2) in
  Twlog.logf "tui_app.submit_prompt v=%d text=%s patch=%s/%s/%s -> v=%d action=%s"
    s.version (Twlog.esc text) (Twlog.esc patch) (Twlog.esc arg1)
    (Twlog.esc arg2) next.version (action_s action);
  (next, action)
let dequeue s =
  let entry = Twlog.pop_or "dequeue" "0|||continue" in
  let patch, arg1, arg2, action_enc = parse_script_entry entry in
  let action = parse_action action_enc in
  let next = bump (apply_patch s patch arg1 arg2) in
  Twlog.logf "tui_app.dequeue v=%d patch=%s/%s/%s -> v=%d action=%s"
    s.version (Twlog.esc patch) (Twlog.esc arg1) (Twlog.esc arg2)
    next.version (action_s action);
  (next, action)
let tick s =
  let entry = Twlog.pop_or "tick" "0" in
  let fields = Twlog.fields entry in
  let get i = match List.nth_opt fields i with Some v -> v | None -> "" in
  Twlog.logf "tui_app.tick v=%d script=%s" s.version (Twlog.esc entry);
  match get 0 with
  | "form" ->
      (match !Form_present.presenter with
       | Some presenter ->
           let outcome = presenter
             ~session_id:(if get 1 = "-" then None else Some (get 1))
             ~title:(get 2)
             ~fields:[ { Form_present.name="field1"; label="Field One" };
                       { Form_present.name="field2"; label="Field Two" } ]
             ~timeout_ms:(if get 3 = "-" then None
                          else Some (int_of_string (get 3))) in
           Twlog.logf "tick.form outcome=%s"
             (match outcome with
              | Some o -> Form_present.outcome_s o | None -> "-")
       | None -> Twlog.logf "tick.form no_presenter");
      bump s
  | "driveui" ->
      (match !Drive_ui.harness_slot with
       | Some harness ->
           (match get 1 with
            | "capture" ->
                Twlog.logf "tick.driveui.capture %s"
                  (Twlog.esc (Json.to_string (harness.Drive_ui.capture ())))
            | "state" ->
                Twlog.logf "tick.driveui.state %s"
                  (Twlog.esc (Json.to_string (harness.Drive_ui.state ())))
            | "snapshot" ->
                Twlog.logf "tick.driveui.snapshot %s"
                  (Twlog.esc (Json.to_string (harness.Drive_ui.snapshot ())))
            | "matches" ->
                Twlog.logf "tick.driveui.matches text=%s -> %s"
                  (Twlog.esc (get 2))
                  (Twlog.bool_s (harness.Drive_ui.matches (get 2)))
            | "execute" ->
                let params =
                  match Json.parse (get 3) with
                  | Ok json -> json | Error _ -> Json.Object [] in
                (match harness.Drive_ui.execute (get 2) params with
                 | Ok json -> Twlog.logf "tick.driveui.execute method=%s -> ok %s"
                       (Twlog.esc (get 2)) (Twlog.esc (Json.to_string json))
                 | Error message ->
                     Twlog.logf "tick.driveui.execute method=%s -> error %s"
                       (Twlog.esc (get 2)) (Twlog.esc message))
            | _ -> Twlog.logf "tick.driveui unknown")
       | None -> Twlog.logf "tick.driveui no_harness");
      bump s
  | "goal_hook" ->
      goal_command_hook := Some (fun ~session_id ~text ~files ~mentions
          ~delivery ->
        Twlog.logf
          "goal_command_hook session=%s text=%s files=[%s] mentions=[%s] delivery=%s"
          (Twlog.esc session_id) (Twlog.esc text) (Twlog.list_s files)
          (Twlog.list_s mentions)
          (match delivery with `Steer -> "steer" | `Queue -> "queue");
        if get 1 = "error" then Error (get 2) else Ok ());
      bump s
  | "same" -> s
  | patch -> bump (apply_patch s patch (get 1) (get 2))
let drive ?shared_state ?on_render ?ask ?poll_event ?on_pending_action
    ~on_settle ~transport s prompt =
  ignore shared_state;
  Twlog.logf "tui_app.drive v=%d transport=%s prompt=%s render=%s ask=%s poll=%s pending=%s"
    s.version (Twlog.esc transport) (Twlog.esc prompt)
    (if on_render = None then "none" else "some")
    (if ask = None then "none" else "some")
    (if poll_event = None then "none" else "some")
    (if on_pending_action = None then "none" else "some");
  let state = ref s in
  let rec run_steps () =
    match Twlog.pop "drive" with
    | None -> ()
    | Some entry ->
        let fields = Twlog.fields entry in
        let get i = match List.nth_opt fields i with Some v -> v | None -> "" in
        (match get 0 with
         | "render" ->
             (match on_render with
              | Some render -> render !state
              | None -> Twlog.logf "drive.render no_callback")
         | "ask" ->
             (match ask with
              | Some ask_fn ->
                  let decision, message = ask_fn
                    { Permission.session_id=get 1; id="perm-1" } in
                  Twlog.logf "drive.ask session=%s -> decision=%s message=%s"
                    (Twlog.esc (get 1)) (Twlog.esc decision)
                    (Twlog.opt_s message)
              | None -> Twlog.logf "drive.ask no_callback")
         | "poll" ->
             (match poll_event with
              | Some poll ->
                  let next, action = poll !state in
                  state := next;
                  Twlog.logf "drive.poll -> v=%d action=%s" next.version
                    (action_s action)
              | None -> Twlog.logf "drive.poll no_callback")
         | "pending" ->
             let action_enc =
               String.concat "|"
                 (let rec drop n = function
                    | [] -> [] | _ :: rest when n > 0 -> drop (n-1) rest
                    | l -> l in
                  drop 1 fields) in
             let action = parse_action action_enc in
             (match on_pending_action with
              | Some handler ->
                  state := handler action !state;
                  Twlog.logf "drive.pending action=%s -> v=%d"
                    (action_s action) !state.version
              | None -> Twlog.logf "drive.pending no_callback action=%s"
                  (action_s action))
         | "settle" ->
             on_settle !state.live.app.tui.Tui.session;
             Twlog.logf "drive.settle session=%s"
               (Twlog.esc !state.live.app.tui.Tui.session.Session.id)
         | "patch" ->
             state := bump (apply_patch !state (get 1) (get 2) (get 3));
             Twlog.logf "drive.patch %s/%s/%s -> v=%d" (Twlog.esc (get 1))
               (Twlog.esc (get 2)) (Twlog.esc (get 3)) !state.version
         | other -> Twlog.logf "drive.unknown %s" (Twlog.esc other));
        run_steps ()
  in
  run_steps ();
  let result = bump !state in
  Twlog.logf "tui_app.drive done -> v=%d" result.version;
  (result, Continue)
