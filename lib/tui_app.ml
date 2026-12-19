(* TUI component integration: one state machine composing the
   already-aligned pieces, interface 1:1 opencode.
   - Tui_live: turn lifecycle, streaming fold, spinner, two-stage
     esc interrupt, permission footer (routes/session).
   - Tui_input: prompt textarea editing, history, paste folding,
     @// autocomplete (component/prompt).
   - Tui_dialog: command palette and model/agent/session select
     dialogs (component/command-palette and dialog components);
     the theme list
     (dialog-theme-list) is built here from Tui_themes.
   - Tui_sidebar: session sidebar, vertical session tabs and the
     composer tabs (routes/session/sidebar, session-tabs, composer).
   - Tui_themes: theme registry/resolution; applying a theme fans
     the resolved Tui_theme.t out to every component so no piece
     renders with a stale theme.
   Key routing follows the original layering: permission footer,
   then dialog, then composer, then leader/global bindings, then
   the prompt (autocomplete claims its keys before ctrl+p opens
   the palette). Rendering composes columns tabs | content |
   sidebar with the ui/layout.ts widths; a dialog takes the whole
   screen, exactly as Tui_live renders it. Pure state/step/render;
   the caller owns transport, session switching effects and the
   terminal loop. *)

type dialog_kind =
  | Palette | Models | Agents | Sessions | Themes | Connect
  | Variants | Mcps | Skills | Settings
  | Open | Workspaces | Experiments | Stash | Usage_select
  | Timeline | Fork | Message_actions | Diff_source | Diff_base
  | Queued_prompts | Pending_steer | Plugin_dialog | Plugins_list

type panel_kind =
  | Help | Status | Debug | Usage | Rename | Mcp_detail
  | Highlights | Pair | Update | Image_preview | Shell_output
  | Error_details | Usage_model | Secret
  | Go_upsell | Go_upsell_connect | Btw | Btw_prompt | Worktree_name | Goal_panel | Execute_panel
  | Alert | Export_options | Export_result | Workspace_changes
  | Compact | Diff | Plugins | Stats | Terminal | Open_new_worktree

(* dialog-integration.tsx subviews: account management, method
   selection, key/OAuth/command/external flows and form fields.
   The executor (wiring/cli) performs the effects the actions
   below request and feeds attempts/output/errors back through
   the set_connect_* setters. *)
type connect_prompt = {
  cp_integration : string;
  cp_title : string;
  cp_error : string option;
  cp_text : string;
  cp_cursor : int;
}

type connect_form = {
  cf_integration : string;
  cf_method : string;
  cf_title : string;
  cf_fields : Auth_login.form_field list;
  cf_answers : (string * Json.t) list;
  cf_done : string list; (* answered or skipped field keys *)
  cf_selected : int;
  cf_editing : bool;
  cf_text : string;
  cf_cursor : int;
  cf_error : string option;
  cf_opened : bool;
  cf_opening : bool; (* Opening link… transition in flight *)
  cf_multi : string list;
  cf_filter : string; (* DialogSelect search text for select fields *)
}

type connect_view =
  | Connect_accounts of {
      integration_id : string;
      dialog : Tui_dialog.state;
      deleting : string option;
    }
  | Connect_methods of {
      integration_id : string;
      dialog : Tui_dialog.state;
    }
  | Connect_key of connect_prompt
  | Connect_oauth of {
      integration_id : string;
      title : string;
      attempt : Connect.attempt option;
      message : string;
    }
  | Connect_oauth_code of connect_prompt * Connect.attempt
  | Connect_oauth_paste of connect_prompt * Connect.attempt
  | Connect_command of {
      integration_id : string;
      title : string;
      output : string;
      message : string;
    }
  | Connect_rename_account of {
      integration_id : string;
      credential_id : string;
      text : string;
      cursor : int;
    }
  | Connect_form of connect_form

(* component/prompt submit delivery (session/inbox.ts): Enter
   steers -- admitted at once, promoted before the agent's next
   model call even mid-work, shown as a pending row; leader+return
   queues -- parked until the current work finishes, then one at
   a time, shown in the queued dock above the composer. *)
type delivery = Steer | Queue

type pending_prompt = {
  pending_session_id : string;
  pending_id : string;
  pending_text : string;
  pending_files : Tui_input.file_chip list;
  pending_mentions : Tui_input.mention list;
  pending_delivery : delivery;
  pending_admitted_at : int64;
}

type state = {
  live : Tui_live.state;
  input : Tui_input.state;
  sidebar : Tui_sidebar.sidebar;
  tabs : Tui_sidebar.tabs_state;
  composer : Tui_sidebar.composer;
  dialog : (dialog_kind * Tui_dialog.state) option;
  panel : (panel_kind * Tui_dialogs.panel) option;
  variants : string list;
  variant_current : string option;
  model_variants : (string * string list) list;
  mcp_servers : Tui_dialogs.mcp_server list;
  plugin_failed : int;
  skills : Tui_dialogs.skill_load;
  settings_stored : Tui_dialogs.setting -> Tui_dialogs.setting_value option;
  settings_current : string option; (* DialogConfig current *)
  themes_return_settings : bool; (* theme picker opened from Settings *)
  form_prompt : Form_present.view option;
  (* session that owns the pending form (data.session.form.list
     is per session): switching tabs hides it, returning
     re-shows it; it is never cleared by navigation *)
  form_owner : string option;
  (* session that was current when the permission ask was
     raised (routes/session/index.tsx permissions() is scoped
     to the route session plus descendants): switching tabs
     hides the footer, returning re-shows it, exactly like
     the form; the ask stays pending meanwhile *)
  permission_owner : string option;
  usage_lines : string list;
  usage_view : Tui_dialogs.usage_view;
  usage_model : Tui_dialogs.usage_model_detail option;
  debug_entries : Tui_dialogs.debug_entry list;
  candidates : Tui_input.candidates;
  commands : Tui_dialog.command list;
  models : Tui_dialog.model_entry list;
  agents : (string * string option) list;
  agent_colors : (string * string option) list;
  sessions : Tui_dialog.session_entry list;
  session_all_projects : bool;
  session_pinned : string list;
  session_tabs_enabled : bool;
  session_to_delete : string option;
  rename_target : string option;
  integrations : Connect.integration list;
  themes : Tui_themes.registry;
  theme_name : string;
  theme_mode : Tui_theme.mode;
  theme_error : string option;
  (* prompts admitted mid-turn (steer/queue), tagged with the
     session they were typed for: a switch must neither drop
     them nor run them against the wrong session's history *)
  queued : pending_prompt list;
  paste_buffer : string;
  debug_copied : bool;
  mcp_loading : string list;
  rename_text : string;
  rename_cursor : int; (* byte offset in rename_text *)
  secret_name : string;
  footer_hover : int option;
  toast_hovered : bool;
  toast : string option;
  screens : Tui_screens.data;
  toast_queue : Tui_screens.toast_queue;
  screen_scroll : int;
  transcript_offset : int option;
  (* routes/session scrollbox: None = sticky bottom, Some n =
     n lines from the transcript top (independent scroll state) *)
  update_active : int;
  image_index : int;
  image_failed : bool;
  (* rich media (component/media/viewer.tsx + pip.tsx): the
     fullscreen viewer's gallery/playback and the floating pip.
     [media_viewer] distinguishes it from the legacy
     DialogImagePreview both sharing Image_preview. No video
     decoder in the cell renderer: position/playing are the
     transport state the keys and tick drive. *)
  media_items : Tui_screens.media_item list;
  media_viewer : bool;
  media_info : bool;
  media_keys : bool;
  media_keys_scroll : int;
  media_osd : (string * float) option; (* message, expiry epoch *)
  media_playing : bool;
  media_position : float;
  media_duration : float;
  media_muted : bool;
  media_volume : float;
  media_loop : bool;
  media_zoom : float;
  pip_item : Tui_screens.media_item option;
  pip_playing : bool;
  pip_position : float;
  pip_duration : float;
  pip_muted : bool;
  pip_volume : float;
  pip_loop : bool;
  pip_moved : (int * int) option;
  media_tick_at : float;
  shell_copied : Tui_screens.shell_copy option;
  (* DialogShellOutput target: (shell job id, last poll epoch);
     shell-tab.tsx select opens it, dialog-shell-output.tsx polls
     shell.get + shell.output every 1s while open *)
  shell_job : (string * float) option;
  error_copied : bool;
  stash_to_delete : string option;
  workspace_to_delete : string option;
  workspace_removing : string option;
  experiments_saving : bool;
  connect_view : connect_view option;
  model_integration : string option; (* DialogModel integrationID *)
  model_discover_until : float option; (* dialog-model.tsx 10s discovering *)
  session_search_due : float option; (* dialog-session-list.tsx 150ms debounce *)
  (* command-palette.tsx matched resource: remote session.get
     for an id the local snapshot misses *)
  palette_lookup :
    (string
    * [ `Loading | `Found of Tui_dialog.session_entry | `Missing ])
    option;
  palette_lookup_pending : bool;
  (* util/scroll.ts: fractional wheel remainder + acceleration
     burst (last tick epoch, consecutive rapid ticks) *)
  scroll_remainder : float;
  scroll_burst : (float * int) option;
  (* feature dialogs (dialog-go-upsell, btw, goal, dialog-execute,
     dialog-alert, dialog-export-*, dialog-workspace-file-changes):
     caller-fed snapshots, app layer owns keys/actions *)
  go_selected : string;
  go_reset : string option;
  go_attempt : Tui_screens.go_upsell_attempt option;
  go_connect_title : string;
  btw_question : string;
  btw_answer : string;
  btw_copied : bool;
  goal_view : Tui_screens.goal_view option;
  execute_view : Tui_screens.execute_view option;
  execute_copied : Tui_screens.execute_copy option;
  alert_title : string;
  alert_message : string;
  export_options : Tui_screens.export_options;
  export_row : string;
  export_path : string;
  export_copied : bool;
  workspace_changes : Tui_screens.workspace_file_change list;
  workspace_changes_active : string;
  workspace_changes_confirm : string * string;
  message_target : string option;
  (* feature-plugin surfaces (diff-viewer/plugins/stats/
     terminal-pane/home update slot) *)
  fork_pending : bool;
  diff_selected : int option;
  diff_scroll : int;
  diff_reviewed : string list;
  diff_tree : bool;
  diff_single : bool;
  diff_expanded : int list;
  diff_hunk : (int * int * int) option;
  diff_view : string;
  diff_help : bool;
  diff_g_pending : bool;
  (* DiffBaseDialog resource: debounced search phases *)
  diff_base_status : [ `Idle | `Loading | `Error ];
  diff_base_due : (float * string * bool) option;
  (* dialog-open.tsx view: None = projects, Some id = worktrees
     subview; snapshot restores filter/selection on back *)
  open_view_project : string option;
  open_snapshot : (string * string option) option;
  plugin_selected : int;
  plugin_show_internal : bool;
  plugin_detail : Tui_feature.plugin_entry option;
  plugin_checking : bool;
  plugin_updating : string list;
  plugin_disabled : string list;
  terminal_active : bool;
  terminal_title : string;
  terminal_screen : Tui_feature.vt option;
  terminal_failure : string option;
  terminal_entries : (string * string) list;
  update_dismissed : bool;
  update_hovered : bool;
  workspace_changes_title : string option;
  workspace_changes_message : string option;
  mouse_press : (int * int) option;
  (* util/selection.ts + opentui renderer selection: drag
     anchor/end cells, kept after release (copy never clears) *)
  text_selection : ((int * int) * (int * int)) option;
  text_selecting : bool;
  (* opentui multi-click: (time, x, y, count) of last press;
     count 2 = word behavior, 3 = line, then cycles. Kept
     across copy-on-select release (clearing it would reset
     multi-click history, util/selection.ts). *)
  click_history : (float * int * int * int) option;
  sel_behavior : [ `Cell | `Word | `Line ];
  sel_anchor_span : ((int * int) * (int * int)) option;
  (* selection clip column [lo, hi): transcript content column,
     or the full width on diff/dialog surfaces (opentui
     selection is renderer-global; only selectable=false
     renderables -- tabs/logo/media -- are excluded) *)
  sel_clip : (int * int) option;
  (* drag-selection edge autoscroll: (direction, pointer x,
     last step time); tick scrolls while pointer held beyond
     the transcript viewport edge *)
  sel_autoscroll : (int * int * float) option;
  scrollbar_drag : int option;
  (* transcript scrollbar thumb drag: grab offset within thumb *)
  tab_hovered : string option;
  tab_marquee_offset : int;
  tab_marquee_at : float; (* last marquee step, 80ms cadence *)
  (* session-tabs.tsx drag: dragging session, preview target
     index (ordered preview renders), didDrag suppresses click *)
  tab_dragging : string option;
  tab_preview : (string * int) option;
  tab_did_drag : bool;
  (* per-tab prompt draft, restored on tab switch *)
  tab_drafts : (string * Tui_input.state) list;
  (* per-tab transcript scroll (context/session-tabs.tsx
     scrollAnchors): leaving a tab scrolled up and returning
     must land back at the same place, not sticky-bottom *)
  tab_scroll : (string * int option) list;
  (* per-session live turn state: sessions run concurrently
     (the original's server executions are per session), so
     switching away stashes the running turn's live fold and
     returning restores it instead of resetting to idle *)
  live_by_session : (string * Tui_live.state) list;
  plugin_panel_focused : bool;
  (* copy glyph at an assistant answer's end: (message id,
     check expiry) after a click copied its text *)
  copy_icon_copied : (string * float) option;
  tab_menu : (int * int * string option * string option * int option) option;
  pending_steer_target : string option;
  compaction_queued : (string * int) option;
  location_unavailable : string option;
  workspace_recovery : bool;
}

type action =
  | Continue
  | Exit
  | Submit of string
  | Shell_command of string
  | Command of string
  | Interrupt
  | Background
  | Permission_reply of Mini_service.permission_reply
  | Activate_session of string
  | Palette_session_lookup of string
  | Model_selected of string
  | Agent_selected of string
  | Theme_selected of string
  | Composer_select of Tui_sidebar.composer_tab_id * int
  | Composer_interrupt of Tui_sidebar.composer_tab_id * int
  | Open_editor of string
  | Connect_selected of string
  | Connect_prompt_warning
  | Connect_method_selected of string * string
  | Connect_key_submit of string * string
  | Connect_account_activate of string
  | Connect_account_rename of string * string
  | Connect_account_delete of string
  | Connect_oauth_open of string
  | Connect_oauth_copy of string
  | Connect_oauth_complete of string * string
  | Connect_form_answer of string * string * (string * Json.t) list
    (* integration, method, answers *)
  | Variant_selected of string option
  | Mcp_selected of string
  | Skill_selected of string
  | Setting_changed of string * Tui_dialogs.setting_value
  | Setting_open_picker of string
  | Mcp_toggle of string
  | Mcp_sign_in of string
  | Debug_copy of string
  | Rename_submit of string * string (* session id, title *)
  | Session_delete of string
  | Session_pin_toggle of string
  | Session_all_projects of bool
  | Secret_submit of string * string (* name, value (masked entry) *)
  | Secret_remove of string (* name *)
  | Open_selected of Tui_screens.open_target
  | Open_new_worktree of string * string option (* project id, name *)
  | Workspace_selected of Worktree.selection
  | Workspace_new
  | Workspace_delete of string
  | Workspace_refresh
  | Workspace_move of string
  | Experiment_changed of string * bool
  | Stash_selected of string
  | Stash_delete of string
  | Update_action of Tui_screens.update_action
  | Shell_copy of Tui_screens.shell_copy * string
  | Error_copy of string
  | Error_investigate of string
  | Error_back
  | Toast_action of string
  | Open_url of string
  | Go_upsell_action of string
  | Go_connect_copy of string
  | Go_connect_open of string
  | Go_connect_cancel
  | Btw_copy of string
  | Copy_selection of string
  | Paste_clipboard
  | Goal_command of string
  | Execute_copy of Tui_screens.execute_copy * string
  | Alert_confirm
  | Export_confirm of Tui_screens.export_options * string
  | Export_result_copy of string
  | Export_result_close
  | Workspace_changes_choice of string
  | Workspace_changes_cancel
  | Terminal_input of string
  | Onboarding_dismiss
  | Sidebar_mcp_open_changed of bool
  | Sidebar_todo_open_changed of bool
  | Plugin_panel_close

let tui state = state.live.app.tui

(* Debug FPS overlay: original app.debug toggles the renderer
   debug overlay (app.tsx toggleDebugOverlay); OPENCODE_DEBUG_FPS=1
   enables it at startup. Off by default, so the default screen
   is unchanged. Stats are fed by the wiring draw loop. *)
let debug_fps_enabled =
  ref
    (match Sys.getenv_opt "OPENCODE_DEBUG_FPS" with
     | Some ("1" | "true") -> true
     | _ -> false)

let debug_fps_stats = ref (0., 0.)
let toggle_debug_fps () = debug_fps_enabled := not !debug_fps_enabled

(* Renderer console (app.tsx app.console -> renderer.console
   .toggle()): an overlay of captured log lines over the bottom
   of the frame. Lines are fed through console_log by the wiring
   / cli log path; toggling clears any open dialog, as the
   original command does. *)
let console_open = ref false
let console_lines : string list ref = ref []

let toggle_console () = console_open := not !console_open
let console_is_open () = !console_open

let console_mutex = Mutex.create ()

let console_log line =
  Mutex.lock console_mutex;
  let lines = !console_lines @ [ line ] in
  let excess = List.length lines - 200 in
  console_lines :=
    (if excess <= 0 then lines
    else
      let rec drop n = function
        | [] -> []
        | _ :: rest when n > 0 -> drop (n - 1) rest
        | kept -> kept
      in
      drop excess lines);
  Mutex.unlock console_mutex

let console_captured () = !console_lines

(* Host inbox admission for mid-turn prompts: the wiring/cli
   admits the pending prompt into the session inbox at once, so
   a steer promotes before the next model call (load_history)
   and a queue stays parked. Update covers delivery change
   (queue->steer, steer->queue) and cancel (delete/undo). *)
let pending_admit_hook : (pending_prompt -> unit) ref = ref (fun _ -> ())

let pending_update_hook :
    (string -> string -> [ `Steer | `Queue | `Cancel ] -> unit) ref =
  ref (fun _ _ _ -> ())

let set_pending_hooks ~admit ~update =
  pending_admit_hook := admit;
  pending_update_hook := update

(* Server (session.command) slash execution, installed by the
   host: prompt/index.tsx submitInner checks the location
   command list (config/markdown commands, init/review/automation
   builtins, MCP prompts, plugin transform commands) and sends
   session.command instead of a prompt. The hook executes the
   command server-side and returns the prompt text it admits
   (template/MCP expansion), [Ok None] when execution admitted
   elsewhere (subagent command), [Error message] on failure, or
   [None] when the name is not a server command at all (the
   typed text then goes to the model as an ordinary prompt,
   like the original). *)
let server_command_hook :
    (session_id:string ->
     name:string ->
     args:string ->
     (string option, string) result option)
    ref =
  ref (fun ~session_id:_ ~name:_ ~args:_ -> None)

(* Busy /goal executes at once (session.command delivery steer:
   pause/clear land immediately, kickoff/resume synthetic steers
   into the running turn), never as a pending user prompt. The
   cli fills this with the goal plugin execute; Ok true = a
   synthetic was admitted. *)
let goal_command_hook :
    (session_id:string ->
     text:string ->
     files:Tui_input.file_chip list ->
     mentions:Tui_input.mention list ->
     delivery:[ `Steer | `Queue ] ->
     (bool, string) result)
    option
    ref =
  ref None

let set_goal_command_hook hook = goal_command_hook := Some hook

(* Typed /goal attachments for the idle/queued drive: submit
   admits no user message (goal.ts synthetic notice only), so the
   composer files + delivery park here keyed by session and the
   transport's goal execute takes them for the kickoff prompt
   (goal.ts attached branch). Busy /goal passes files straight
   through the hook instead. *)
let goal_submit_stash :
    (string
    * Tui_input.file_chip list
    * Tui_input.mention list
    * [ `Steer | `Queue ])
    list
    ref =
  ref []

let stash_goal_submit ~session_id ~files ~mentions ~delivery =
  goal_submit_stash :=
    (session_id, files, mentions, delivery)
    :: List.filter
         (fun (id, _, _, _) -> id <> session_id)
         !goal_submit_stash

let take_goal_submit ~session_id =
  match
    List.find_opt (fun (id, _, _, _) -> id = session_id) !goal_submit_stash
  with
  | Some (_, files, mentions, delivery) ->
      goal_submit_stash :=
        List.filter
          (fun (id, _, _, _) -> id <> session_id)
          !goal_submit_stash;
      (files, mentions, delivery)
  | None -> ([], [], `Steer)

(* goal.tsx createGoal: rpc changed events keep the footer/dialog
   current without a data refresh. The goal plugin's emit_changed
   lands here (latest per session wins); the wiring loop drains
   on its idle tick and applies only the current session's. *)
let goal_changed_mutex = Mutex.create ()

let goal_changed_mailbox :
    (string * Tui_screens.goal_view option) list ref =
  ref []

let notify_goal_changed ~session_id goal =
  Mutex.lock goal_changed_mutex;
  goal_changed_mailbox :=
    (session_id, goal)
    :: List.filter (fun (id, _) -> id <> session_id) !goal_changed_mailbox;
  Mutex.unlock goal_changed_mutex

let take_goal_changed () =
  Mutex.lock goal_changed_mutex;
  let pending = !goal_changed_mailbox in
  goal_changed_mailbox := [];
  Mutex.unlock goal_changed_mutex;
  pending
let debug_fps_is_enabled () = !debug_fps_enabled
let set_frame_stats ~fps ~frame_ms = debug_fps_stats := (fps, frame_ms)

let toast_active state = state.toast_queue.Tui_screens.current <> None

let width state = state.live.app.width
let height state = state.live.app.height

(* config diffs.view (routes/session Edit + permission): the
   string setting, plus the transcript enum form *)
let diff_view_setting state =
  match
    state.settings_stored
      (List.find
         (fun (setting : Tui_dialogs.setting) ->
           setting.path = [ "diffs"; "view" ])
         Tui_dialogs.settings)
  with
  | Some (Tui_dialogs.SString value) -> value
  | _ -> "auto"

let diff_view_of_setting state =
  match diff_view_setting state with
  | "split" -> Tui_message.Split
  | "unified" -> Tui_message.Unified
  | _ -> Tui_message.Auto

(* config diffs.wrap (app.tsx diffWrapMode): "word" default *)
let diff_wrap_setting state =
  match
    state.settings_stored
      (List.find
         (fun (setting : Tui_dialogs.setting) ->
           setting.path = [ "diffs"; "wrap" ])
         Tui_dialogs.settings)
  with
  | Some (Tui_dialogs.SString "none") -> "none"
  | _ -> "word"

let diff_wrap_of_setting state =
  match diff_wrap_setting state with
  | "none" -> Tui_message.Wrap_none
  | _ -> Tui_message.Wrap_word
(* util/scroll.ts getScrollAcceleration: acceleration on ->
   MacOSScrollAccel, else CustomSpeedScroll(scroll.speed ?? 3).
   Fractional speeds accumulate across ticks (opentui scrollbox
   keeps the remainder); acceleration grows the step over a
   rapid burst and resets after a pause. *)
let scroll_setting state path =
  match
    List.find_opt
      (fun (setting : Tui_dialogs.setting) -> setting.path = path)
      Tui_dialogs.settings
  with
  | Some setting -> state.settings_stored setting
  | None -> None

let scroll_step ?(now = Unix.gettimeofday ()) state direction =
  let sign = match direction with `Down -> 1. | `Up -> -1. in
  let acceleration =
    match scroll_setting state [ "scroll"; "acceleration" ] with
    | Some (Tui_dialogs.SBool true) -> true
    | _ -> false
  in
  if acceleration then
    let burst =
      match state.scroll_burst with
      | Some (last, count) when now -. last < 0.12 -> count + 1
      | _ -> 0
    in
    let step = 1. +. (float_of_int (min burst 12) *. 0.75) in
    let total = state.scroll_remainder +. (sign *. step) in
    let delta = int_of_float total in
    ( {
        state with
        scroll_remainder = total -. float_of_int delta;
        scroll_burst = Some (now, burst);
      },
      delta )
  else
    let speed =
      match scroll_setting state [ "scroll"; "speed" ] with
      | Some (Tui_dialogs.SNumber value) when value > 0. -> value
      | _ -> 3.
    in
    let total = state.scroll_remainder +. (sign *. speed) in
    let delta = int_of_float total in
    ( {
        state with
        scroll_remainder = total -. float_of_int delta;
        scroll_burst = None;
      },
      delta )

let is_running state = Tui_live.is_running state.live

(* composer/tabs.ts busyCounts + footer.tsx live labels: running
   background shells/scripts/subagents of this session. The shell
   registry is Background_jobs (kind Shell, status Running); scripts
   are codemode jobs (main session only, scripts-tab.tsx); subagents
   are family sessions with a live drive (drive_running is defined
   below, so the count is completed at the footer render site). *)
let running_shell_jobs state =
  Background_jobs.list (tui state).Tui.session.Session.id
  |> List.filter (fun (job : Background_jobs.job) ->
         job.kind = Background_jobs.Shell && job.status = Running)

let running_script_jobs state =
  let session = (tui state).Tui.session in
  if session.Session.parentID <> None then []
  else Codemode_exec.running_jobs session.Session.id

let live_label count noun =
  if count = 0 then None
  else Some (Printf.sprintf "%d %s%s" count noun (if count = 1 then "" else "s"))

(* scripts-tab.tsx scriptLabel: first non-empty trimmed line of the
   execute call that backgrounded this job, else "Script". *)
let script_label state (job : Codemode_exec.job_info) =
  let session = (tui state).Tui.session in
  let code =
    Session.history session
    |> List.fold_left
         (fun found message ->
           match message with
           | Message.Assistant { content; _ } ->
               List.fold_left
                 (fun found part ->
                   match part with
                   | Message.Tool
                       {
                         name = "execute";
                         state =
                           Message.Completed
                             { input; metadata = Some metadata; _ };
                         _;
                       }
                     when List.assoc_opt "jobID" metadata
                          = Some (Message.String job.id) -> (
                       match List.assoc_opt "code" input with
                       | Some (Message.String code) -> Some code
                       | _ -> found)
                   | _ -> found)
                 found content
           | _ -> found)
         None
  in
  match code with
  | None -> "Script"
  | Some code ->
      String.split_on_char '\n' code
      |> List.map String.trim
      |> List.find_opt (fun line -> line <> "")
      |> Option.value ~default:"Script"

let script_elapsed (job : Codemode_exec.job_info) =
  let ms = max 0. ((Unix.gettimeofday () -. job.started_at) *. 1000.) in
  if ms < 60_000. then Printf.sprintf "%ds" (int_of_float (ms /. 1000.))
  else
    let seconds = int_of_float (ms /. 1000.) in
    if seconds < 3600 then
      Printf.sprintf "%dm %ds" (seconds / 60) (seconds mod 60)
    else Printf.sprintf "%dh %dm" (seconds / 3600) (seconds mod 3600 / 60)

(* Refresh the composer's Shell/Scripts tabs from the live job
   registries (shell-tab.tsx entries: running shells by command
   first line; scripts-tab.tsx registers only while a script runs,
   label + elapsed). Subagents/Terminals entries are state-owned. *)
let composer_with_live_jobs state =
  let composer = state.composer in
  if not composer.open_ then composer
  else
    let shells = running_shell_jobs state in
    let scripts = running_script_jobs state in
    let shell_entries =
      List.map
        (fun (job : Background_jobs.job) ->
          Option.value job.command ~default:""
          |> String.split_on_char '\n' |> List.hd)
        shells
    in
    let script_entries =
      List.map
        (fun job -> script_label state job ^ "  " ^ script_elapsed job)
        scripts
    in
    let entries =
      composer.entries
      |> List.filter (fun (tab, _) ->
             tab <> Tui_sidebar.Shell && tab <> Tui_sidebar.Scripts)
      |> fun rest ->
      (Tui_sidebar.Shell, shell_entries)
      :: (if scripts = [] then rest
          else (Tui_sidebar.Scripts, script_entries) :: rest)
    in
    let entry_ids =
      composer.entry_ids
      |> List.filter (fun (tab, _) ->
             tab <> Tui_sidebar.Shell && tab <> Tui_sidebar.Scripts)
      |> fun rest ->
      (Tui_sidebar.Shell, List.map (fun (j : Background_jobs.job) -> j.id) shells)
      :: (if scripts = [] then rest
          else
            ( Tui_sidebar.Scripts,
              List.map (fun (j : Codemode_exec.job_info) -> j.id) scripts )
            :: rest)
    in
    let registered =
      [ Tui_sidebar.Subagents; Tui_sidebar.Shell ]
      @ (if scripts = [] then [] else [ Tui_sidebar.Scripts ])
      @ (if List.mem Tui_sidebar.Terminals composer.registered then
           [ Tui_sidebar.Terminals ]
         else [])
    in
    let active_tab =
      if List.mem composer.active_tab registered then composer.active_tab
      else Tui_sidebar.Subagents
    in
    { composer with registered; active_tab; entries; entry_ids }

let leader_pending state =
  match state.live.app.leader with
  | Tui_dialog.Leader_pending _ -> true
  | Idle -> false

let leader_deadline state =
  match state.live.app.leader with
  | Tui_dialog.Leader_pending deadline -> Some deadline
  | Idle -> None

let arm_leader ~now state =
  let app = state.live.app in
  {
    state with
    live =
      {
        state.live with
        app =
          {
            app with
            leader =
              Tui_dialog.Leader_pending
                (now
                +. (float_of_int state.screens.leader_timeout_ms
                    /. 1000.));
          };
      };
  }
let dialog_open state =
  state.dialog <> None || state.panel <> None
  || state.connect_view <> None

(* config/index.tsx useNewDesigns: on unless turned off *)
(* dialog-help.tsx: shortcut label from the keybind registry *)
let palette_shortcut state =
  match Tui_keybind.keys_for state.screens.keybinds "command.palette.show" with
  | key :: _ -> key
  | [] -> "ctrl+p"

let new_designs state =
  List.assoc_opt "new-designs" state.screens.experiments_config
  <> Some false

(* --- layout (ui/layout.ts via Tui_sidebar constants) --- *)

type layout = {
  tabs_width : int;
  tabs_horizontal : bool;
  sidebar_width : int;
  content_width : int;
}

(* config/index.tsx: tabs.layout defaults "horizontal"; the
   vertical rail only when configured vertical (app.tsx
   tabsVertical). Home has no session tab strip and no sidebar;
   the session sidebar is auto only when the content column is
   wider than 120 (component/session-frame.tsx wide). *)
let tabs_vertical state =
  match
    List.find_opt
      (fun (setting : Tui_dialogs.setting) ->
        setting.path = [ "tabs"; "layout" ])
      Tui_dialogs.settings
  with
  | Some setting -> (
      match state.settings_stored setting with
      | Some (Tui_dialogs.SString "vertical") -> true
      | _ -> false)
  | None -> false


(* app.tsx copyOnSelectEnabled: terminal.copy config, default
   "select" (win32 "manual"); manual copies on right-click /
   Ctrl+C, select copies on drag release (util/selection.ts). *)
let copy_on_select_enabled state =
  match
    List.find_opt
      (fun (setting : Tui_dialogs.setting) ->
        setting.path = [ "terminal"; "copy" ])
      Tui_dialogs.settings
  with
  | Some setting -> (
      match state.settings_stored setting with
      | Some (Tui_dialogs.SString "manual") -> false
      | _ -> true)
  | None -> true

let selection_bounds ((ax, ay), (bx, by)) =
  if ay < by || (ay = by && ax <= bx) then ((ax, ay), (bx, by))
  else ((bx, by), (ax, ay))

(* cell-range slice of a plain line, wide graphemes count 2 *)
let line_cells line lo hi =
  let buf = Buffer.create 64 in
  let cell = ref 0 in
  List.iter
    (fun g ->
      let w = max 1 (Tui_util.grapheme_width g) in
      if !cell + w > lo && !cell < hi then Buffer.add_string buf g;
      cell := !cell + w)
    (Tui_util.graphemes line);
  Buffer.contents buf

let rtrim s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = ' ' do decr n done;
  String.sub s 0 !n

(* Selection is clipped to the transcript/content column
   [clip_lo, clip_hi): the sidebar (and tab strip) never
   highlight and never enter the copied text. *)
let selection_text ?(clip_lo = 0) ?(clip_hi = max_int) lines selection =
  let (x1, y1), (x2, y2) = selection_bounds selection in
  lines
  |> List.mapi (fun y line -> (y, line))
  |> List.filter (fun (y, _) -> y >= y1 && y <= y2)
  |> List.map (fun (y, line) ->
         let lo = max clip_lo (if y = y1 then x1 else clip_lo) in
         let hi = min clip_hi (if y = y2 then x2 + 1 else clip_hi) in
         rtrim (line_cells line lo hi))
  |> String.concat "\n"

(* reverse-video the selected cells, ANSI-aware. Plain segments
   are grapheme-split once (O(n) per line); splitting the whole
   remaining suffix per grapheme made large selections freeze. *)
let highlight_selection_line line lo hi =
  let buf = Buffer.create (String.length line + 16) in
  let cell = ref 0 in
  let on = ref false in
  let n = String.length line in
  let emit_plain segment =
    List.iter
      (fun g ->
        let w = max 1 (Tui_util.grapheme_width g) in
        let sel = !cell + w > lo && !cell < hi in
        if sel && not !on then (Buffer.add_string buf "\027[7m"; on := true);
        if (not sel) && !on then
          (Buffer.add_string buf "\027[27m"; on := false);
        Buffer.add_string buf g;
        cell := !cell + w)
      (Tui_util.graphemes segment)
  in
  let rec go i =
    if i < n then
      if line.[i] = '\027' && i + 1 < n && line.[i + 1] = '[' then begin
        let j = ref (i + 2) in
        while
          !j < n
          && not (Char.code line.[!j] >= 0x40 && Char.code line.[!j] <= 0x7e)
        do
          incr j
        done;
        let stop = min n (!j + 1) in
        Buffer.add_substring buf line i (stop - i);
        if !on then Buffer.add_string buf "\027[7m";
        go stop
      end
      else begin
        let j = ref i in
        while
          !j < n
          && not
               (line.[!j] = '\027' && !j + 1 < n && line.[!j + 1] = '[')
        do
          incr j
        done;
        emit_plain (String.sub line i (!j - i));
        go !j
      end
  in
  go 0;
  if !on then Buffer.add_string buf "\027[27m";
  Buffer.contents buf

let apply_selection_highlight ?(clip_lo = 0) ?(clip_hi = max_int) state lines =
  match state.text_selection with
  | None -> lines
  | Some selection ->
      let (x1, y1), (x2, y2) = selection_bounds selection in
      List.mapi
        (fun y line ->
          if y < y1 || y > y2 then line
          else
            highlight_selection_line line
              (max clip_lo (if y = y1 then x1 else clip_lo))
              (min clip_hi (if y = y2 then x2 + 1 else clip_hi)))
        lines

(* --- multi-click word/line spans (opentui SelectionBehavior
   "word" / "line"): span of the word or trimmed line under a
   cell in plain rendered lines, clipped to the content
   column. Clicking whitespace / past the text gives no word
   span (original: empty word selection, triple click still
   selects the line). --- *)
let cell_class g =
  if g = " " || g = "\t" then `Space
  else if String.length g = 1 then
    let c = g.[0] in
    if
      (c >= 'a' && c <= 'z')
      || (c >= 'A' && c <= 'Z')
      || (c >= '0' && c <= '9')
      || c = '_'
    then `Word
    else `Punct
  else `Word

(* (cell, width, grapheme) triples for a plain line *)
let line_cell_spans line =
  let cell = ref 0 in
  List.map
    (fun g ->
      let w = max 1 (Tui_util.grapheme_width g) in
      let at = !cell in
      cell := !cell + w;
      (at, w, g))
    (Tui_util.graphemes line)

let word_span_at ~clip_lo ~clip_hi lines x y =
  match List.nth_opt lines y with
  | None -> None
  | Some line -> (
      let spans = line_cell_spans line in
      match
        List.find_opt (fun (at, w, _) -> x >= at && x < at + w) spans
      with
      | None -> None
      | Some (_, _, g) when cell_class g = `Space -> None
      | Some (at, _, g) ->
          let cls = cell_class g in
          let same (a, _, gg) =
            a >= clip_lo && a < clip_hi && cell_class gg = cls
          in
          let before =
            spans |> List.filter (fun (a, _, _) -> a < at) |> List.rev
          in
          let rec take_same acc = function
            | ((a, w, _) as span) :: rest when same span ->
                take_same ((a, w) :: acc) rest
            | _ -> acc
          in
          let left = take_same [] before in
          let right =
            take_same []
              (List.filter (fun (a, _, _) -> a > at) spans)
          in
          let lo =
            match left with (a, _) :: _ -> a | [] -> at
          in
          let hi =
            match right with
            | (a, w) :: _ -> a + w - 1
            | [] ->
                let w =
                  match
                    List.find_opt (fun (a, _, _) -> a = at) spans
                  with
                  | Some (_, w, _) -> w
                  | None -> 1
                in
                at + w - 1
          in
          if lo < clip_lo || lo >= clip_hi then None
          else Some ((max clip_lo lo, y), (min (clip_hi - 1) hi, y)))

let line_span_at ~clip_lo ~clip_hi lines y =
  match List.nth_opt lines y with
  | None -> None
  | Some line ->
      let spans =
        line_cell_spans line
        |> List.filter (fun (at, _, g) ->
               at >= clip_lo && at < clip_hi && cell_class g <> `Space)
      in
      (match (spans, List.rev spans) with
       | (lo, _, _) :: _, (at, w, _) :: _ ->
           Some ((lo, y), (min (clip_hi - 1) (at + w - 1), y))
       | _ -> None)

(* extend a word/line anchor span to the span under (x, y) *)
let extend_span ~clip_lo ~clip_hi lines behavior anchor x y =
  let target =
    match behavior with
    | `Word -> word_span_at ~clip_lo ~clip_hi lines x y
    | `Line -> line_span_at ~clip_lo ~clip_hi lines y
    | `Cell -> None
  in
  let (ax1, ay1), (ax2, ay2) = anchor in
  let earlier (x1, y1) (x2, y2) =
    if y1 < y2 || (y1 = y2 && x1 <= x2) then (x1, y1) else (x2, y2)
  in
  let later (x1, y1) (x2, y2) =
    if y1 > y2 || (y1 = y2 && x1 >= x2) then (x1, y1) else (x2, y2)
  in
  match target with
  | None ->
      (* whitespace / past text: extend to the cell itself *)
      (earlier (ax1, ay1) (x, y), later (ax2, ay2) (x, y))
  | Some ((tx1, ty1), (tx2, ty2)) ->
      (earlier (ax1, ay1) (tx1, ty1), later (ax2, ay2) (tx2, ty2))

let is_home state =
  Session.history (tui state).Tui.session = []
  && not (is_running state)
  &&
  match
    List.find_opt
      (fun (tab : Tui_sidebar.tab) ->
        tab.session_id = state.tabs.Tui_sidebar.active)
      state.tabs.Tui_sidebar.tabs
  with
  | Some tab -> tab.draft || tab.title = None
  | None -> true

let layout_of ~width state =
  let width = max 1 width in
  let home = is_home state in
  let vertical = tabs_vertical state in
  let tabs_width =
    if
      state.tabs.tabs = [] || not vertical
      || (home && List.length state.tabs.tabs <= 1)
    then 0
    else if Tui_sidebar.tabs_fit_vertically width then
      Tui_sidebar.sidebar_width
    else Tui_sidebar.tabs_compact_width
  in
  let sidebar_width =
    match state.screens.plugin_panel with
    | Some (_, _, presentation) when not home ->
        (* session-frame rightPane panel replaces sidebar;
           fullscreen (or below split min width) takes the
           whole frame, split defaults to half clamped *)
        if
          presentation = "fullscreen"
          || width - tabs_width < Tui_sidebar.panel_split_min_width
        then max 0 (width - tabs_width)
        else
          Tui_sidebar.clamp_pane_width
            (max 1 ((width - tabs_width) / 2))
            (width - tabs_width)
    | _ ->
        if
          state.sidebar.visible && not home
          && width - tabs_width > 120
          (* --mem 32 and below: minimal UI, no sidebar *)
          && not (Gc_policy.minimal_ui ())
        then Tui_sidebar.sidebar_width
        else 0
  in
  {
    tabs_width;
    tabs_horizontal =
      state.tabs.tabs <> [] && not vertical
      && ((not home) || List.length state.tabs.tabs > 1);
    sidebar_width;
    content_width = max 1 (width - tabs_width - sidebar_width);
  }

let layout state = layout_of ~width:(width state) state

(* Hover marquee runs only on the horizontal strip and only
   while the hovered title overflows its cell; the vertical
   rail has no marquee. Anything else is a static hover. *)
let tab_marquee_active state =
  (not (Gc_policy.minimal_ui ()))
  && (layout state).tabs_horizontal
  && Tui_sidebar.hover_marquee_active ~width:(width state) state.tabs
       state.tab_hovered

(* Something on screen animates on the idle tick (hovered tab
   marquee at MARQUEE_INTERVAL 80ms, plugin panel/slot reactive
   re-render, running turn): the wiring loop must wake at
   animation cadence, not the 500ms idle poll -- at 500ms the
   marquee stepped twice a second and the FPS overlay read
   2.0fps on the home screen. A hovered tab whose title fits
   does not animate: counting it kept the loop redrawing the
   whole frame every 80ms after every tab click (the pointer
   rests on the strip), freezing/flashing web terminals. *)
let animation_active state =
  state.sel_autoscroll <> None
  || tab_marquee_active state
  || state.screens.plugin_panel <> None
  || state.screens.plugin_slot_texts <> []
  || Tui_live.is_running state.live

(* Prompt textarea inner width: content minus border and padding
   (component/prompt padding 2, narrow <44 padding 1). *)
let input_width_of content_width =
  let padding = if content_width < 44 then 1 else 2 in
  max 1 (content_width - 1 - padding)

(* Prompt textarea visual rows (component/prompt textarea soft
   wrap): long input wraps at the inner width instead of
   truncating, the box grows to maxHeight max(6, height/3) rows
   and scrolls so the cursor row stays visible. Render, height
   accounting and cursor position all share this mapping. *)
type prompt_visual = {
  pv_rows : string list;
  pv_start : int;
  pv_shown : int;
  pv_cursor_row : int;
  pv_cursor_col : int;
}

let prompt_visual ~prompt_width ~height state =
  let inner = input_width_of prompt_width in
  let text = state.input.text in
  let ranges = Tui_util.wrap_rows inner text in
  let cursor_row, cursor_col =
    Tui_util.wrap_cursor inner text state.input.cursor
  in
  (* cursor wrapped past an exactly-full final row: one extra
     blank visual row *)
  let ranges =
    if cursor_row >= List.length ranges then
      ranges @ [ (String.length text, String.length text) ]
    else ranges
  in
  let total = List.length ranges in
  let max_lines = max 6 (height / 3) in
  let shown = min total max_lines in
  let start =
    max 0 (min (total - shown) (cursor_row - shown + 1))
  in
  {
    pv_rows =
      List.map
        (fun (a, b) -> String.sub text a (b - a))
        ranges;
    pv_start = start;
    pv_shown = shown;
    pv_cursor_row = cursor_row;
    pv_cursor_col = cursor_col;
  }

(* --- theme fan-out --- *)

let apply_theme_to_state state theme =
  (* terminal-pane createEffect: theme change rewrites the
     embedded terminal palette *)
  (match state.terminal_screen with
   | Some screen -> Tui_feature.vt_apply_theme_palette screen theme
   | None -> ());
  let app = state.live.app in
  let tui = { app.tui with Tui.theme } in
  let color_enabled = tui.Tui.color_enabled in
  {
    state with
    live = { state.live with app = { app with tui } };
    sidebar = { state.sidebar with theme; color_enabled };
    tabs = { state.tabs with theme; color_enabled };
    composer = { state.composer with theme; color_enabled };
    dialog =
      Option.map
        (fun (kind, dialog) ->
          (kind, { dialog with Tui_dialog.theme; color_enabled }))
        state.dialog;
    panel =
      Option.map
        (fun (kind, panel) ->
          (kind, { panel with Tui_dialogs.theme; color_enabled }))
        state.panel;
  }

let set_theme state name =
  match Tui_themes.resolve state.themes name state.theme_mode with
  | Ok theme ->
      ( { (apply_theme_to_state state theme) with
          theme_name = name;
          theme_error = None;
        },
        Theme_selected name )
  | Error message -> ({ state with theme_error = Some message }, Continue)

let set_theme_mode state mode =
  let state = { state with theme_mode = mode } in
  match Tui_themes.resolve state.themes state.theme_name mode with
  | Ok theme ->
      ({ (apply_theme_to_state state theme) with theme_error = None }, Continue)
  | Error message -> ({ state with theme_error = Some message }, Continue)

let toggle_theme_mode state =
  set_theme_mode state
    (match state.theme_mode with
     | Tui_theme.Dark -> Tui_theme.Light
     | Tui_theme.Light -> Tui_theme.Dark)

(* --- construction --- *)

let sync_input state =
  let app = state.live.app in
  let mode =
    match state.input.mode with
    | Tui_input.Normal -> Tui.Normal
    | Tui_input.Shell -> Tui.Shell
  in
  let tui = { app.tui with Tui.input = state.input.text; mode } in
  { state with live = { state.live with app = { app with tui } } }

let create ?(width = 80) ?(height = 24) ?sidebar ?tabs ?composer
    ?(candidates = Tui_input.no_candidates)
    ?(commands = Tui_dialog.default_commands) ?(models = []) ?(agents = [])
    ?(agent_colors = [])
    ?(sessions = []) ?(session_all_projects = false)
    ?(session_pinned = []) ?(session_tabs_enabled = true) ?(integrations = []) ?(variants = []) ?variant_current
    ?(model_variants = [])
    ?(mcp_servers = []) ?(plugin_failed = 0) ?(skills = Tui_dialogs.Loaded [])
    ?(settings_stored = fun _ -> None) ?(usage_lines = []) ?usage_view
    ?(debug_entries = []) ?(screens = Tui_screens.default_data)
    ?(themes = Tui_themes.empty_registry)
    ?(theme_name = "opencode") ?(theme_mode = Tui_theme.Dark) tui =
  let width, height = Tui_util.clamp_terminal_size width height in
  let session_id = Session.id tui.Tui.session in
  let sidebar =
    match sidebar with
    | Some sidebar -> sidebar
    | None ->
        Tui_sidebar.create_sidebar
          ~title:
            (Option.value tui.Tui.session.title ~default:"Untitled session")
          ?directory:
            (if tui.Tui.directory = "" then None else Some tui.Tui.directory)
          ~theme:tui.Tui.theme ~color_enabled:tui.Tui.color_enabled ()
  in
  let tabs =
    match tabs with
    | Some tabs -> tabs
    | None ->
        Tui_sidebar.create_tabs ~theme:tui.Tui.theme
          ~color_enabled:tui.Tui.color_enabled
          [
            Tui_sidebar.make_tab
              ?title:tui.Tui.session.title session_id;
          ]
          session_id
  in
  let composer =
    match composer with
    | Some composer -> composer
    | None ->
        Tui_sidebar.create_composer ~theme:tui.Tui.theme
          ~color_enabled:tui.Tui.color_enabled ()
  in
  let state =
    {
      live = Tui_live.create ~width ~height tui;
      input =
        Tui_input.create ~width:(max 1 (width - 3))
          ~history:
            (Prompt_attach.load_history
               (Global_paths.current ()).Global_paths.state)
          ();
      sidebar;
      tabs;
      composer;
      dialog = None;
      panel = None;
      variants;
      variant_current;
      model_variants;
      mcp_servers;
      plugin_failed;
      skills;
      settings_stored;
      settings_current = None;
      themes_return_settings = false;
      form_prompt = None;
      form_owner = None;
      permission_owner = None;
      usage_lines;
      usage_view =
        Option.value usage_view
          ~default:(Tui_dialogs.Usage_lines_view usage_lines);
      usage_model = None;
      debug_entries;
      candidates;
      commands;
      models;
      agents;
      agent_colors;
      sessions;
      session_all_projects;
      session_pinned;
      session_tabs_enabled;
      session_to_delete = None;
      rename_target = None;
      integrations;
      themes;
      theme_name;
      theme_mode;
      theme_error = None;
      queued = [];
      paste_buffer = "";
      debug_copied = false;
      mcp_loading = [];
      rename_text = "";
      rename_cursor = 0;
      secret_name = "";
      footer_hover = None;
      toast_hovered = false;
      toast = None;
      screens;
      toast_queue = Tui_screens.toast_empty;
      screen_scroll = 0;
      transcript_offset = None;
      update_active = 0;
      image_index = 0;
      image_failed = false;
      media_items = [];
      media_viewer = false;
      media_info = false;
      media_keys = false;
      media_keys_scroll = 0;
      media_osd = None;
      media_playing = false;
      media_position = 0.;
      media_duration = 0.;
      media_muted = false;
      media_volume = 1.;
      media_loop = false;
      media_zoom = 1.;
      pip_item = None;
      pip_playing = false;
      pip_position = 0.;
      pip_duration = 0.;
      pip_muted = false;
      pip_volume = 1.;
      pip_loop = false;
      pip_moved = None;
      media_tick_at = 0.;
      shell_copied = None;
      shell_job = None;
      error_copied = false;
      stash_to_delete = None;
      workspace_to_delete = None;
      workspace_removing = None;
      experiments_saving = false;
      connect_view = None;
      model_integration = None;
      model_discover_until = None;
      session_search_due = None;
      palette_lookup = None;
      palette_lookup_pending = false;
      scroll_remainder = 0.;
      scroll_burst = None;
      go_selected = "subscribe";
    go_reset = None;
      go_attempt = None;
      go_connect_title = "Connect an integration";
      btw_question = "";
      btw_answer = "";
      btw_copied = false;
      goal_view = None;
      execute_view = None;
      execute_copied = None;
      alert_title = "";
      alert_message = "";
      export_options =
        {
          Tui_screens.export_format = Tui_screens.Export_markdown;
          export_location = Tui_screens.Export_project;
          export_thinking = true;
          export_tools = true;
          export_sanitize = false;
          export_active = "markdown";
        };
      export_row = "format";
      export_path = "";
      export_copied = false;
      workspace_changes = [];
      workspace_changes_active = "yes";
      workspace_changes_confirm = ("confirm", "enter");
      message_target = None;
      fork_pending = false;
      diff_selected = None;
      diff_scroll = 0;
      diff_reviewed = [];
      diff_tree = true;
      diff_single = false;
      diff_expanded = [];
      diff_hunk = None;
      diff_view =
        (* diff-viewer view(): stored preference, else split *)
        (match
           settings_stored
             (List.find
                (fun (setting : Tui_dialogs.setting) ->
                  setting.path = [ "diffs"; "view" ])
                Tui_dialogs.settings)
         with
         | Some (Tui_dialogs.SString "unified") -> "unified"
         | _ -> "split");
      diff_help = false;
      diff_g_pending = false;
      diff_base_status = `Idle;
      diff_base_due = None;
      open_view_project = None;
      open_snapshot = None;
      plugin_selected = 0;
      plugin_show_internal = false;
      plugin_detail = None;
      plugin_checking = false;
      plugin_updating = [];
      plugin_disabled =
        List.filter_map
          (fun (entry : Tui_feature.plugin_entry) ->
            if entry.runtime = `Tui && entry.status = "inactive" then
              entry.id
            else None)
          screens.plugin_entries;
      terminal_active = false;
      terminal_title = "";
      terminal_screen = None;
      terminal_failure = None;
      terminal_entries = [];
      update_dismissed = false;
      update_hovered = false;
      workspace_changes_title = None;
      workspace_changes_message = None;
      mouse_press = None;
      text_selection = None;
      text_selecting = false;
      click_history = None;
      sel_behavior = `Cell;
      sel_anchor_span = None;
      sel_clip = None;
      sel_autoscroll = None;
      scrollbar_drag = None;
      tab_hovered = None;
      tab_marquee_offset = 0;
      tab_marquee_at = 0.;
      tab_dragging = None;
      tab_preview = None;
      tab_did_drag = false;
      tab_drafts = [];
      tab_scroll = [];
      live_by_session = [];
      plugin_panel_focused = false;
      copy_icon_copied = None;
      tab_menu = None;
      pending_steer_target = None;
      compaction_queued = None;
      location_unavailable = None;
      workspace_recovery = false;
    }
  in
  let state, _ = set_theme state theme_name in
  let content = (layout state).content_width in
  {
    state with
    input =
      {
        state.input with
        width =
          input_width_of
            (if is_home state then min content 75 else content);
      };
  }

(* --- data setters (caller-fed snapshots) --- *)

let set_candidates state candidates = { state with candidates }

(* autocomplete candidates for the current route: session-route
   slash commands are absent on home (keymap layers register per
   route in the original) *)
let candidates_for state =
  if not (is_home state) then state.candidates
  else
    {
      state.candidates with
      Tui_input.commands =
        List.filter
          (fun (o : Tui_input.completion_option) ->
            o.queueable || o.command_id <> None
            || not (Tui_slash.is_session_command_name o.value))
          state.candidates.commands;
    }
let set_commands state commands = { state with commands }
let set_models state models = { state with models }

(* Catalog lands after the first frame (async startup): fill the
   model/provider ids when none was chosen yet and sync the
   display labels + context limit from the catalog entry. *)
let set_model_labels state ~provider ~model ~model_label ~provider_label
    ~context_limit =
  let app = state.live.app in
  let tui = app.tui in
  let tui =
    {
      tui with
      Tui.model = (if tui.Tui.model = "" then model else tui.Tui.model);
      provider =
        (if tui.Tui.provider = "" then provider else tui.Tui.provider);
      (* a stale/light catalog snapshot whose entry name fell
         back to the model id must not clobber the display label
         already resolved (busy composer showed the lowercase id
         while idle showed the configured name) *)
      model_label =
        (if
           tui.Tui.model_label <> ""
           && (model_label = "" || model_label = tui.Tui.model)
           && tui.Tui.model_label <> model_label
         then tui.Tui.model_label
         else model_label);
      provider_label =
        (if
           tui.Tui.provider_label <> ""
           && (provider_label = "" || provider_label = tui.Tui.provider)
           && tui.Tui.provider_label <> provider_label
         then tui.Tui.provider_label
         else provider_label);
      context_limit =
        (match context_limit with
         | Some _ -> context_limit
         | None -> tui.Tui.context_limit);
    }
  in
  { state with live = { state.live with app = { app with tui } } }
let set_agents state agents = { state with agents }

(* context/local.tsx agent color: override + visible index synced
   into the prompt state whenever the agent changes *)
let sync_agent_color state =
  let agent = (tui state).Tui.agent in
  let rec index i = function
    | [] -> 0
    | (id, _) :: _ when id = agent -> i
    | _ :: rest -> index (i + 1) rest
  in
  let app = state.live.app in
  let tui =
    {
      app.tui with
      Tui.agent_color_override =
        Option.value (List.assoc_opt agent state.agent_colors)
          ~default:None;
      agent_index = index 0 state.agent_colors;
    }
  in
  { state with live = { state.live with app = { app with tui } } }

let set_agent_colors state agent_colors =
  sync_agent_color { state with agent_colors }
let set_sessions state sessions = { state with sessions }

let set_session_prefs state ~pinned ~tabs_enabled =
  { state with session_pinned = pinned; session_tabs_enabled = tabs_enabled }
let set_integrations state integrations = { state with integrations }
let set_variants state variants variant_current =
  { state with variants; variant_current }
let set_mcp_servers state mcp_servers = { state with mcp_servers }
let set_plugin_failed state plugin_failed = { state with plugin_failed }
let set_skills state skills = { state with skills }
let set_settings_stored state settings_stored = { state with settings_stored }
let set_form_prompt state form_prompt =
  {
    state with
    form_prompt;
    form_owner =
      (match form_prompt with
       | Some _ -> (
           match state.form_owner with
           | Some owner -> Some owner
           | None -> Some (Session.id (tui state).Tui.session))
       | None -> None);
  }

let form_prompt_of state = state.form_prompt
let form_owner_of state = state.form_owner
let set_form_owner state form_owner = { state with form_owner }

(* The pending form renders only in its owning session
   (routes/session/index.tsx forms() is scoped to the route
   session plus descendants/global). *)
let visible_form state =
  match (state.form_prompt, state.form_owner) with
  | Some view, Some owner
    when owner = Session.id (tui state).Tui.session ->
      Some view
  | Some view, None -> Some view
  | _ -> None
(* The pending permission renders only in its owning session
   (or an ancestor of the requesting child session, matching
   permissions() = route + descendants). *)
let visible_permission state =
  match state.live.Tui_live.permission with
  | None -> None
  | Some pending ->
      let current = Session.id (tui state).Tui.session in
      let request = pending.Tui_live.request in
      let rec descendant id =
        id = current
        ||
        match
          List.find_opt
            (fun (entry : Tui_dialog.session_entry) -> entry.id = id)
            state.sessions
        with
        | Some entry -> (
            match entry.parent_id with
            | Some parent -> descendant parent
            | None -> false)
        | None -> false
      in
      if
        current = request.session_id
        || state.permission_owner = Some current
        || descendant request.session_id
      then Some pending
      else None

let awaiting_visible_permission state =
  visible_permission state <> None

(* routes/session/location-missing.tsx: only a typed
   LocationNotFound (directory gone) blocks the prompt; remote
   workspace locations never probe the host filesystem. *)
let compute_location_unavailable (session : Session.t) =
  let directory = session.location.directory in
  if
    directory = "" || session.location.workspaceID <> None
    || Session.history session = []
  then None
  else if
    try Sys.is_directory directory with Sys_error _ -> false
  then None
  else Some directory

let location_unavailable state =
  match state.location_unavailable with
  | Some directory
    when directory = (tui state).Tui.session.location.directory ->
      Some directory
  | _ -> compute_location_unavailable (tui state).Tui.session

(* CompactionQueued divider visibility: optimistic admission
   until a compaction message lands in history. *)
let compaction_queued_visible state =
  match state.compaction_queued with
  | Some (session_id, at)
    when session_id = Session.id (tui state).Tui.session ->
      let history = Session.history (tui state).Tui.session in
      not
        (history
        |> List.filteri (fun i _ -> i >= at)
        |> List.exists (fun m -> Message.type_name m = "compaction"))
  | _ -> false

(* session-tabs.tsx TabContextMenu actions *)
type tab_menu_action = { menu_title : string; menu_run : bool }

let tab_menu_actions state =
  match state.tab_menu with
  | None -> []
  | Some (_, _, Some _, _, _) ->
      [
        { menu_title = Tui_sidebar.new_session_tab_title; menu_run = true };
        { menu_title = "Rename"; menu_run = true };
        { menu_title = "Copy session ID"; menu_run = true };
        { menu_title = "Close"; menu_run = true };
      ]
  | Some (_, _, None, _, _) ->
      let closed =
        state.tabs.Tui_sidebar.closed
        |> List.filter (fun (entry : Tui_sidebar.closed_tab) ->
               not
                 (List.exists
                    (fun (tab : Tui_sidebar.tab) ->
                      tab.session_id = entry.tab.session_id)
                    state.tabs.Tui_sidebar.tabs))
        |> List.rev
        |> List.filteri (fun i _ -> i < 10)
      in
      { menu_title = "Recently closed tabs"; menu_run = false }
      :: (match closed with
          | [] -> [ { menu_title = "No recently closed tabs"; menu_run = false } ]
          | _ ->
              List.map
                (fun (entry : Tui_sidebar.closed_tab) ->
                  {
                    menu_title =
                      Option.value entry.tab.title
                        ~default:"Untitled session";
                    menu_run = true;
                  })
                closed)

let tab_menu_geometry state =
  match state.tab_menu with
  | None -> None
  | Some (x, y, _, _, selected) ->
      let actions = tab_menu_actions state in
      let w = width state and h = height state in
      let menu_width =
        min w
          (List.fold_left
             (fun acc action ->
               max acc (min 50 (Tui.text_width action.menu_title + 2)))
             20 actions)
      in
      let menu_height = min (List.length actions) h in
      let top = max 0 (min (y + 1) (h - menu_height)) in
      let left = max 0 (min x (w - menu_width)) in
      Some (left, top, menu_width, menu_height, actions, selected)

let set_permission_owner state permission_owner =
  { state with permission_owner }

let set_usage_lines state usage_lines =
  { state with usage_lines; usage_view = Tui_dialogs.Usage_lines_view usage_lines }

let set_usage_view state usage_view = { state with usage_view }
let set_usage_model state usage_model = { state with usage_model }
let set_screens state (screens : Tui_screens.data) =
  let app = state.live.app in
  let tui =
    {
      app.tui with
      Tui.thinking_show = screens.session_thinking_show;
      session_grouping_auto = screens.session_grouping_auto;
      session_verbosity = screens.session_verbosity;
      session_markdown_source = screens.session_markdown_source;
    }
  in
  {
    state with
    screens;
    live = { state.live with app = { app with tui } };
  }
let show_toast ?now state toast =
  let now = Option.value now ~default:(Unix.gettimeofday () *. 1000.0) in
  {
    state with
    toast_queue = Tui_screens.toast_show ~now_ms:now state.toast_queue toast;
    toast = Some toast.Tui_screens.message;
  }

let set_toast state toast =
  match toast with
  | None ->
      {
        state with
        toast = None;
        toast_queue =
          Tui_screens.toast_dismiss
            ~now_ms:(Unix.gettimeofday () *. 1000.0) state.toast_queue;
      }
  | Some message ->
      show_toast state
        (Tui_screens.toast_make ~variant:Tui_screens.Toast_info message)
let mcp_settled state name =
  { state with mcp_loading = Tui_effects.mcp_settle state.mcp_loading name }
let set_debug_entries state debug_entries = { state with debug_entries }

(* External JS plugin ui.dialog: caller-built dialog shown while
   the host run blocks awaiting the answer. *)
let open_plugin_dialog state dialog =
  { state with dialog = Some (Plugin_dialog, dialog); panel = None }

let close_plugin_dialog state = { state with dialog = None }
let set_themes state themes = { state with themes }
let update_sidebar state update = { state with sidebar = update state.sidebar }
let set_composer state composer = { state with composer }

let set_usage state ?tokens ?percent ?cost () =
  update_sidebar state (fun sidebar ->
      {
        sidebar with
        tokens = (match tokens with Some _ -> tokens | None -> sidebar.tokens);
        percent =
          (match percent with Some _ -> percent | None -> sidebar.percent);
        cost = Option.value cost ~default:sidebar.cost;
      })

(* Caller performed the session switch effect: point the shell at
   the new session, retitle the sidebar, activate its tab. *)
let switch_session state (session : Session.t) =
  let app = state.live.app in
  let directory =
    if session.location.directory = "" then app.tui.directory
    else session.location.directory
  in
  (* context/local.tsx current(): per-session agent/model win
     over the global choice when the session carries them *)
  let tui =
    let tui = { app.tui with Tui.session; input = ""; directory } in
    let tui =
      match session.agent with
      | Some agent -> { tui with Tui.agent }
      | None -> tui
    in
    match session.model with
    | Some (model : Message.model_ref) ->
        let entry =
          List.find_opt
            (fun (e : Tui_dialog.model_entry) ->
              e.provider_id = model.providerID && e.model_id = model.id)
            state.models
        in
        {
          tui with
          Tui.provider = model.providerID;
          model = model.id;
          variant = model.variant;
          model_label =
            (match entry with
             | Some e -> e.name
             | None ->
                 if tui.Tui.provider = model.providerID
                    && tui.Tui.model = model.id
                 then tui.Tui.model_label
                 else "");
          provider_label =
            (match entry with
             | Some e -> e.provider_name
             | None ->
                 if tui.Tui.provider = model.providerID then
                   tui.Tui.provider_label
                 else "");
        }
    | None -> tui
  in
  (* stash the outgoing tab's prompt draft, restore the target's:
     clicking between tabs must not eat typed-but-unsent text *)
  let outgoing = Session.id app.tui.Tui.session in
  let tab_drafts =
    (outgoing, state.input)
    :: List.filter (fun (id, _) -> id <> outgoing) state.tab_drafts
  in
  let tab_scroll =
    (outgoing, state.transcript_offset)
    :: List.filter (fun (id, _) -> id <> outgoing) state.tab_scroll
  in
  let transcript_offset =
    if Session.id session = outgoing then state.transcript_offset
    else
      match List.assoc_opt (Session.id session) tab_scroll with
      | Some offset -> offset
      | None -> None
  in
  let input =
    match List.assoc_opt (Session.id session) tab_drafts with
    | Some draft when Session.id session <> outgoing ->
        { draft with Tui_input.width = state.input.width }
    | _ ->
        Tui_input.create ~width:state.input.width
          ~history:state.input.history ()
  in
  (* stash the outgoing session's live turn (it may still be
     running concurrently) and restore the target's *)
  let live_by_session =
    (outgoing, state.live)
    :: List.filter (fun (id, _) -> id <> outgoing) state.live_by_session
  in
  let live =
    if Session.id session = outgoing then state.live
    else
      match List.assoc_opt (Session.id session) live_by_session with
      | Some stashed ->
          {
            stashed with
            Tui_live.app =
              { stashed.Tui_live.app with tui; dialog = None;
                leader = Tui_dialog.Idle };
            (* a pending permission survives the switch hidden
               and re-shows on return (per-session pending) *)
            permission = state.live.Tui_live.permission;
          }
      | None ->
          {
            (Tui_live.of_app
               {
                 app with
                 tui;
                 dialog = None;
                 leader = Tui_dialog.Idle;
               })
            with
            last_error = state.live.last_error;
            permission = state.live.Tui_live.permission;
          }
  in
  let state =
    {
      state with
      live;
      live_by_session;
      input;
      tab_drafts;
      tab_scroll;
      (* the dialog stack is app-level (ui/dialog.tsx): a
         route/tab change under it keeps it open, except the
         session-scoped queued/sessions snapshots *)
      dialog =
        (match state.dialog with
         | Some ((Queued_prompts | Sessions), _) -> None
         | dialog -> dialog);
      panel = state.panel;
      connect_view = state.connect_view;
      (* selection / button state never survives a tab switch:
         a stale anchor made hover motion select text in the
         newly shown session *)
      text_selection = None;
      text_selecting = false;
      click_history = None;
      sel_behavior = `Cell;
      sel_anchor_span = None;
      sel_autoscroll = None;
      mouse_press = None;
      scrollbar_drag = None;
      tab_dragging = None;
      tab_preview = None;
      tab_did_drag = false;
      transcript_offset;
      debug_copied = false;
      rename_text = "";
      rename_cursor = 0;
      secret_name = "";
      session_to_delete = None;
      rename_target = None;
      tab_menu = None;
      location_unavailable = compute_location_unavailable session;
      workspace_recovery = false;
      screens =
        {
          state.screens with
          workspace_project_id = session.projectID;
          workspace_current_directory = Some directory;
        };
    }
  in
  let state =
    update_sidebar state (fun sidebar ->
        {
          sidebar with
          title = Option.value session.title ~default:"Untitled session";
          title_pending = session.title = None;
        })
  in
  let tabs =
    (* session-tabs.tsx: tabs normalize to the root session;
       entering a child keeps the parent tab current *)
    let tab_id =
      match session.parentID with
      | Some parent
        when List.exists
               (fun (tab : Tui_sidebar.tab) -> tab.session_id = parent)
               state.tabs.Tui_sidebar.tabs ->
          parent
      | _ -> Session.id session
    in
    if
      List.exists
        (fun (tab : Tui_sidebar.tab) -> tab.session_id = tab_id)
        state.tabs.Tui_sidebar.tabs
    then fst (Tui_sidebar.activate state.tabs tab_id)
    else if Session.history session = [] then
      (* session.new lands on the home draft tab *)
      {
        state.tabs with
        Tui_sidebar.tabs =
          state.tabs.Tui_sidebar.tabs
          @ [
              Tui_sidebar.make_tab
                ~title:Tui_sidebar.new_session_tab_title ~draft:true
                (Session.id session);
            ];
        active = Session.id session;
      }
    else
      {
        state.tabs with
        Tui_sidebar.tabs =
          state.tabs.Tui_sidebar.tabs
          @ [ Tui_sidebar.make_tab ?title:session.title (Session.id session) ];
        active = Session.id session;
      }
  in
  let tabs =
    { tabs with Tui_sidebar.tabs = Tui_sidebar.dedupe_tabs tabs.Tui_sidebar.tabs }
  in
  sync_agent_color { state with tabs }

(* --- dialogs --- *)

(* dialog-timeline/dialog-fork options: user messages only,
   newest first, footer is the locale time (util/locale.ts time) *)
let user_message_options state =
  Session.history (tui state).Tui.session
  |> List.filter (fun m -> Message.type_name m = "user")
  |> List.rev
  |> List.map (fun m ->
         let tm =
           Unix.localtime
             (Int64.to_float (Message.time_created m) /. 1000.)
         in
         let hour12 =
           let h = tm.Unix.tm_hour mod 12 in
           if h = 0 then 12 else h
         in
         Tui_dialog.make_item ~value:(Message.id m)
           ~title:
             (String.map
                (fun c -> if c = '\n' then ' ' else c)
                (Message.text_of m))
           ~footer:
             (Printf.sprintf "%d:%02d %s" hour12 tm.Unix.tm_min
                (if tm.Unix.tm_hour < 12 then "AM" else "PM"))
           ())


(* DiffBaseDialog (diff-viewer.tsx): search debounced 150ms,
   branches resource loading/error/empty empty-views, footer
   "Remembered until the TUI exits", current strips
   refs/heads|remotes/. *)
let diff_base_current state name =
  let strip_ref value =
    List.fold_left
      (fun value prefix ->
        if
          String.length value > String.length prefix
          && String.sub value 0 (String.length prefix) = prefix
        then
          String.sub value (String.length prefix)
            (String.length value - String.length prefix)
        else value)
      value [ "refs/heads/"; "refs/remotes/" ]
  in
  (match state.screens.diff_base with
   | Some base -> strip_ref base = name
   | None -> false)
  || (state.screens.diff_base = None
      && state.screens.diff_source_detail = Some ("vs " ^ name))

let diff_base_items state names =
  List.map
    (fun name ->
      Tui_dialog.make_item ~value:name ~title:name
        ~current:(diff_base_current state name) ())
    names

let diff_base_dialog state ~status names =
  let theme = (tui state).Tui.theme in
  let color_enabled = (tui state).Tui.color_enabled in
  Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
    ~title:"Base branch"
    ~title_placeholder:"Search local and remote branches"
    ~search_in_title:true ~flat:true ~skip_filter:true
    ~footer_text:"Remembered until the TUI exits"
    ~empty_view:
      (match status with
       | `Loading -> "Loading branches…"
       | `Error -> "Could not load branches. Reopen the picker to try again."
       | `Idle -> "No branches found")
    ~empty_error:(status = `Error)
    (diff_base_items state names)

(* routes/session openQueuedPrompts: this session's queued
   prompts in order, footer "i of n", actions delete (ctrl+d) /
   undo (ctrl+u); select steers (runs next). *)
let pending_in_session session entry =
  Session.history session
  |> List.exists (fun message -> Message.id message = entry.pending_id)

let pending_in_history state entry =
  pending_in_session (tui state).Tui.session entry

(* This session's still-pending prompts: a steer promoted at a
   step boundary is already a history row, not pending. *)
let pending_for_current state =
  let sid = Session.id (tui state).Tui.session in
  state.queued
  |> List.mapi (fun index entry -> (index, entry))
  |> List.filter (fun (_, entry) ->
         entry.pending_session_id = sid
         && not (pending_in_history state entry))

let queued_for_current state =
  pending_for_current state
  |> List.filter (fun (_, entry) -> entry.pending_delivery = Queue)

(* util/project.ts projectName: stored project name, else the
   canonical root basename (not the cwd subdirectory). *)
let current_project_name state =
  let tui = tui state in
  match
    List.find_opt
      (fun (project : Tui_screens.open_project) ->
        project.project_id = Some state.screens.workspace_project_id)
      state.screens.open_projects
  with
  | Some project -> (
      match project.name with
      | Some name when name <> "" -> name
      | _ ->
          if project.canonical = "/" then Filename.basename tui.Tui.directory
          else Filename.basename project.canonical)
  | None -> Filename.basename tui.Tui.directory

let palette_projects state =
  List.filter_map
    (fun (project : Tui_screens.open_project) ->
      Option.map
        (fun id -> (id, project.name, Some project.canonical))
        project.project_id)
    state.screens.open_projects

let open_dialog state kind =
  let tui = tui state in
  let theme = tui.Tui.theme and color_enabled = tui.Tui.color_enabled in
  let dialog =
    match kind with
    | Plugins_list ->
        (* built by open_plugins_dialog below (needs entries) *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
          ~title:"Plugins" ~title_placeholder:"Search" []
    | Plugin_dialog ->
        (* built by the caller (open_plugin_dialog) *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
          ~title:"" ~title_placeholder:"" []
    | Palette ->
        Tui_dialog.command_palette ~theme ~color_enabled
          ~commands:state.commands ~home:(is_home state)
          ~settings:
            (List.map
               (fun (setting : Tui_dialogs.setting) ->
                 {
                   Tui_dialog.setting_id = Tui_dialogs.setting_id setting;
                   setting_title = setting.title;
                   setting_category = setting.category;
                   setting_keywords = setting.keywords;
                 })
               Tui_dialogs.settings)
          ~has_sessions:(state.sessions <> [])
          ~has_variants:
            (match
               List.assoc_opt
                 (tui.Tui.provider ^ "/" ^ tui.Tui.model)
                 state.model_variants
             with
             | Some (_ :: _) -> true
             | _ -> false)
          ~connected:
            (List.exists
               (fun (model : Tui_dialog.model_entry) ->
                 not (model.free && model.provider_id = "opencode"))
               state.models)
          ~sessions:state.sessions ~projects:(palette_projects state) ()
    | Models ->
        let current =
          if tui.Tui.model = "" then None
          else Some (tui.Tui.provider ^ "/" ^ tui.Tui.model)
        in
        let connected =
          List.exists
            (fun (model : Tui_dialog.model_entry) ->
              not (model.free && model.provider_id = "opencode"))
            state.models
        in
        let filtered =
          match state.model_integration with
          | None -> state.models
          | Some integration ->
              List.filter
                (fun (model : Tui_dialog.model_entry) ->
                  model.provider_id = integration
                  || (integration = "opencode"
                     && model.provider_id = "opencode-go"))
                state.models
        in
        (* dialog-model.tsx: right after sign-in an empty
           integration list is Loading models… for 10s; only
           then does a provider-less integration (web search
           key) fall back to every model (tick clears it). *)
        let discovering =
          state.model_integration <> None && filtered = []
          && state.model_discover_until <> None
        in
        let models =
          if state.model_integration <> None && filtered = []
             && not discovering
          then state.models
          else filtered
        in
        let integration_name =
          match state.model_integration with
          | None -> None
          | Some id ->
              Option.map
                (fun (item : Connect.integration) -> item.name)
                (List.find_opt
                   (fun (item : Connect.integration) -> item.id = id)
                   state.integrations)
        in
        Tui_dialog.model_dialog ~theme ~color_enabled ?current ~connected
          ?integration_id:state.model_integration ?integration_name
          ~discovering models
    | Agents ->
        Tui_dialog.agent_dialog ~theme ~color_enabled
          ~current:tui.Tui.agent state.agents
    | Sessions ->
        Tui_dialog.session_dialog ~theme ~color_enabled
          ~current:(Session.id tui.Tui.session)
          ~all_projects:state.session_all_projects
          ~tabs_enabled:state.session_tabs_enabled
          ~pinned:state.session_pinned
          ?to_delete:state.session_to_delete
          ~directory:tui.Tui.directory
          ~project_id:state.screens.workspace_project_id
          ~project_name:(current_project_name state)
          state.sessions
    | Connect ->
        Connect.dialog ~theme ~color_enabled state.integrations
    | Variants ->
        Tui_dialogs.variant_dialog ~theme ~color_enabled
          ?current:state.variant_current state.variants
    | Mcps ->
        Tui_dialogs.mcp_dialog ~theme ~color_enabled
          ~loading:state.mcp_loading state.mcp_servers
    | Skills -> Tui_dialogs.skill_dialog ~theme ~color_enabled state.skills
    | Settings ->
        Tui_dialogs.config_dialog ~theme ~color_enabled
          ?current:state.settings_current
          ~new_designs:(new_designs state) ~stored:state.settings_stored ()
    | Open -> (
        match state.open_view_project with
        | Some project_id ->
            let project =
              List.find_opt
                (fun (p : Tui_screens.open_project) ->
                  p.project_id = Some project_id)
                state.screens.open_projects
            in
            let directories =
              Option.value
                (List.assoc_opt project_id state.screens.open_worktrees)
                ~default:[]
            in
            Tui_screens.open_worktrees_dialog ~theme ~color_enabled
              ~home:state.screens.home
              ~project_name:(Option.bind project (fun p -> p.name))
              ~canonical:
                (match project with
                 | Some p -> p.canonical
                 | None -> tui.Tui.directory)
              ~current_directory:tui.Tui.directory directories
        | None ->
            Tui_screens.open_dialog ~theme ~color_enabled
              ~now_ms:(Unix.gettimeofday () *. 1000.0)
              ~home:state.screens.home
              ~current_directory:tui.Tui.directory
              ~current_session_id:(Some (Session.id tui.Tui.session))
              ~filter:"" ~matched_id:state.screens.open_matched_id
              state.screens.open_sessions state.screens.open_projects)
    | Workspaces ->
        Tui_screens.workspaces_dialog ~theme ~color_enabled
          ~load:state.screens.workspace_load
          ~roots:state.screens.workspace_roots
          ~current_directory:state.screens.workspace_current_directory
          ~sessions:state.screens.workspace_sessions
          ~project_id:state.screens.workspace_project_id
          ~home:state.screens.home ~to_delete:state.workspace_to_delete
          ~removing:state.workspace_removing ()
    | Experiments ->
        Tui_screens.experiments_dialog ~theme ~color_enabled
          ~config:state.screens.experiments_config
          ~flag_enabled:state.screens.experiments_flag_enabled ()
    | Stash ->
        Tui_screens.stash_dialog ~theme ~color_enabled
          ~now_ms:(Unix.gettimeofday () *. 1000.0)
          ~datetime:Tui_dialog.locale_datetime
          ~to_delete:state.stash_to_delete
          state.screens.stash_entries
    | Themes ->
        let options =
          Tui_themes.theme_list state.themes
          |> List.map (fun name ->
                 Tui_dialog.make_item ~value:name ~title:name
                   ~current:(name = state.theme_name) ())
        in
        Tui_dialog.create ~theme ~color_enabled ~current:state.theme_name
          ~kind:Tui_dialog.Commands ~title:Tui_themes.theme_list_title
          ~title_placeholder:Tui_themes.theme_list_placeholder
          ~search_in_title:true options
    | Usage_select -> (
        match state.usage_view with
        | Tui_dialogs.Usage_limits_view { description; rows } ->
            Tui_dialogs.usage_dialog ~theme ~color_enabled ~description
              rows
        | _ ->
            Tui_dialogs.usage_dialog ~theme ~color_enabled
              ~description:"" [])
    | Timeline ->
        (* dialog-timeline.tsx: user messages newest first, title is
           the text with newlines flattened, footer Locale.time *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Sessions
          ~title:"Timeline" ~title_placeholder:"Search timeline"
          ~size:Tui_dialog.Large ~search_in_title:true ~flat:true
          (user_message_options state)
    | Fork ->
        (* dialog-fork.tsx: Full session first, then user messages
           newest first *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Sessions
          ~title:"Fork session" ~title_placeholder:"Search"
          ~size:Tui_dialog.Large ~flat:true
          (Tui_dialog.make_item ~value:"" ~title:"Full session" ()
           :: user_message_options state)
    | Diff_source ->
        (* diff-viewer openSwitchDiffDialog: sources + Base *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
          ~title:"Diff source" ~title_placeholder:"Diff source"
          ~search_in_title:true ~flat:true
          (List.map
             (fun (id, label, description) ->
               Tui_dialog.make_item ~value:id
                 ~title:(label ^ String.make (max 0 (11 - String.length label)) ' ')
                 ~description
                 ~current:(id = state.screens.diff_source)
                 ())
             Tui_feature.diff_sources
           @ [
               Tui_dialog.make_item ~value:"base"
                 ~title:"Base       "
                 ~description:
                   (Option.value state.screens.diff_source_detail
                      ~default:"Choose…")
                 ();
             ])
    | Queued_prompts ->
        let queued = queued_for_current state in
        let count = List.length queued in
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
          ~title:"Queued prompts"
          ~title_placeholder:"Search queued prompts" ~search_in_title:true
          ~flat:true
          ~footer_actions:
            [ ("delete", "ctrl+d"); ("undo", "ctrl+u"); ("steer", "enter") ]
          (List.mapi
             (fun i (index, entry) ->
               Tui_dialog.make_item ~value:(string_of_int index) ~title:entry.pending_text
                 ~footer:
                   (Printf.sprintf "%d of %d" (i + 1) count)
                 ())
             queued)
    | Pending_steer ->
        (* routes/session UserMessage onMouseUp delivery=steer:
           DialogSelect, no filter under new designs *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
          ~title:"Pending steer" ~title_placeholder:"Search actions"
          ~search_in_title:true ~flat:true
          [
            Tui_dialog.make_item ~value:"queue" ~title:"Move to queue" ();
            Tui_dialog.make_item ~value:"cancel" ~title:"Delete" ();
          ]
    | Diff_base -> diff_base_dialog state ~status:`Loading []
    | Message_actions ->
        (* dialog-message.tsx: Jump to / Revert / Copy / Fork *)
        Tui_dialog.create ~theme ~color_enabled ~kind:Tui_dialog.Commands
          ~title:"Message Actions" ~title_placeholder:"Search actions"
          ~search_in_title:true ~flat:true
          [
            Tui_dialog.make_item ~value:"message.jump" ~title:"Jump to"
              ~description:"view message in session" ();
            Tui_dialog.make_item ~value:"session.revert" ~title:"Revert"
              ~description:"undo messages and file changes" ();
            Tui_dialog.make_item ~value:"message.copy" ~title:"Copy"
              ~description:"message text to clipboard" ();
            Tui_dialog.make_item ~value:"session.fork" ~title:"Fork"
              ~description:"create a new session" ();
          ]
  in
  let dialog = { dialog with Tui_dialog.new_designs = new_designs state } in
  let state =
    { state with dialog = Some (kind, dialog); panel = None; footer_hover = None }
  in
  if kind = Diff_base then
    {
      state with
      diff_base_status = `Loading;
      diff_base_due = Some (Unix.gettimeofday (), "", true);
    }
  else if kind = Sessions then
    (* dialog-session-list.tsx: initial resource load *)
    { state with session_search_due = Some (Unix.gettimeofday () +. 0.15) }
  else state

(* dialog-select.tsx preserveSelection: rebuilding a dialog
   after an action (toggle/arm/delete) keeps the filter and the
   selected value; without it stash/workspaces delete-arm on a
   non-first row could never confirm. *)
let reopen_dialog state kind =
  let old =
    match state.dialog with
    | Some (old_kind, dialog) when old_kind = kind -> Some dialog
    | _ -> None
  in
  let state = open_dialog state kind in
  match (old, state.dialog) with
  | Some old, Some (kind, dialog) ->
      let dialog = { dialog with Tui_dialog.filter = old.Tui_dialog.filter } in
      let options = Tui_dialog.visible_options dialog in
      let selected =
        match Tui_dialog.selected_option old with
        | Some item ->
            let rec find index = function
              | [] ->
                  max 0
                    (min old.Tui_dialog.selected
                       (List.length options - 1))
              | (option : Tui_dialog.item) :: rest ->
                  if option.value = item.value then index
                  else find (index + 1) rest
            in
            find 0 options
        | None -> 0
      in
      {
        state with
        dialog =
          Some
            ( kind,
              {
                dialog with
                Tui_dialog.selected;
                navigated = old.Tui_dialog.navigated;
              } );
      }
  | _ -> state

(* dialog-session-list.tsx rebuilds its options from the search
   signal, scope preference, pins and delete arm; preserve the
   filter and selection across those rebuilds. *)
let rebuild_sessions_dialog state =
  match state.dialog with
  | Some (Sessions, dialog) ->
      let tui = tui state in
      let rebuilt =
        Tui_dialog.session_dialog ~theme:tui.Tui.theme
          ~color_enabled:tui.Tui.color_enabled
          ~current:(Session.id tui.Tui.session)
          ~all_projects:state.session_all_projects
          ~tabs_enabled:state.session_tabs_enabled
          ~pinned:state.session_pinned
          ?to_delete:state.session_to_delete ~filter:dialog.filter
          ~selected:dialog.selected ~navigated:dialog.navigated
          ~search_state:
            (match state.session_search_due with
             | Some due when due > Unix.gettimeofday () ->
                 if String.trim dialog.filter = "" then `Loading
                 else `Searching
             | _ -> `Idle)
          ~directory:tui.Tui.directory
          ~project_id:state.screens.workspace_project_id
          ~project_name:(current_project_name state)
          state.sessions
      in
      let rebuilt =
        {
          rebuilt with
          Tui_dialog.scroll_offset = dialog.scroll_offset;
          scroll_reveal = dialog.scroll_reveal;
        }
      in
      { state with dialog = Some (Sessions, rebuilt) }
  | _ -> state

(* command-palette.tsx rebuilds its options from the filter:
   an exact session id prepends the session row. *)
let rebuild_palette_dialog state =
  match state.dialog with
  | Some (Palette, dialog) ->
      (* command-palette.tsx matched resource: a parsed id the
         local snapshot misses starts the remote session.get;
         the step layer turns palette_lookup_pending into the
         Palette_session_lookup action *)
      let state =
        match
          Tui_dialog.palette_session_id ~sessions:state.sessions
            dialog.filter
        with
        | Some id
          when not
                 (List.exists
                    (fun (session : Tui_dialog.session_entry) ->
                      session.id = id)
                    state.sessions) -> (
            match state.palette_lookup with
            | Some (known, _) when known = id -> state
            | _ ->
                {
                  state with
                  palette_lookup = Some (id, `Loading);
                  palette_lookup_pending = true;
                })
        | _ -> state
      in
      let remote_session, searching =
        match state.palette_lookup with
        | Some (_, `Found entry) -> (Some entry, false)
        | Some (_, `Loading) -> (None, true)
        | _ -> (None, false)
      in
      let state = open_dialog state Palette in
      (match state.dialog with
       | Some (Palette, rebuilt) ->
           let rebuilt =
             if dialog.filter = "" then rebuilt
             else
               (* re-run with the typed filter for the session row *)
               let tui = tui state in
               Tui_dialog.command_palette ~theme:tui.Tui.theme
                 ~color_enabled:tui.Tui.color_enabled
                 ~commands:state.commands ~home:(is_home state)
                 ~settings:
                   (List.map
                      (fun (setting : Tui_dialogs.setting) ->
                        {
                          Tui_dialog.setting_id =
                            Tui_dialogs.setting_id setting;
                          setting_title = setting.title;
                          setting_category = setting.category;
                          setting_keywords = setting.keywords;
                        })
                      Tui_dialogs.settings)
                 ~has_sessions:(state.sessions <> [])
                 ~has_variants:
                   (match
                      List.assoc_opt
                        (tui.Tui.provider ^ "/" ^ tui.Tui.model)
                        state.model_variants
                    with
                    | Some (_ :: _) -> true
                    | _ -> false)
                 ~connected:
                   (List.exists
                      (fun (model : Tui_dialog.model_entry) ->
                        not (model.free && model.provider_id = "opencode"))
                      state.models)
                 ~sessions:state.sessions
                 ~projects:(palette_projects state) ~filter:dialog.filter
                 ?remote_session ~searching ()
           in
           let count =
             List.length (Tui_dialog.visible_options rebuilt)
           in
           {
             state with
             dialog =
               Some
                 ( Palette,
                   {
                     rebuilt with
                     Tui_dialog.selected =
                       max 0 (min dialog.selected (max 0 (count - 1)));
                     navigated = dialog.navigated;
                     scroll_offset = dialog.scroll_offset;
                     scroll_reveal = dialog.scroll_reveal;
                   } );
           }
       | _ -> state)
  | _ -> state

(* remote session.get landed (command-palette.tsx matched):
   a hit prepends the session row, a miss drops the Searching
   view; stale results for a changed filter are ignored *)
let apply_palette_lookup state id entry =
  match state.palette_lookup with
  | Some (known, `Loading) when known = id ->
      let state =
        {
          state with
          palette_lookup =
            Some
              ( id,
                match entry with
                | Some (entry : Tui_dialog.session_entry)
                  when entry.id = id ->
                    `Found entry
                | _ -> `Missing );
        }
      in
      rebuild_palette_dialog state
  | _ -> state

let close_dialog state =
  {
    state with
    dialog = None;
    panel = None;
    footer_hover = None;
    connect_view = None;
  }

let open_panel state kind =
  let state =
    match kind with
    | Diff when not (match state.panel with Some (Diff, _) -> true | _ -> false) ->
        let tree = Tui_feature.build_file_tree state.screens.diff_files in
        {
          state with
          diff_expanded = Tui_feature.all_expanded_directories tree;
          diff_help = false;
          diff_g_pending = false;
          diff_scroll = 0;
          diff_selected = None;
          diff_hunk = None;
        }
    | Stats
      when not (match state.panel with Some (Stats, _) -> true | _ -> false) ->
        { state with screen_scroll = 0 }
    | _ -> state
  in
  let tui = tui state in
  let theme = tui.Tui.theme and color_enabled = tui.Tui.color_enabled in
  let panel =
    match kind with
    | Help -> Tui_dialogs.help_panel ~theme ~color_enabled (palette_shortcut state)
    | Status -> Tui_dialogs.status_panel ~theme ~color_enabled state.mcp_servers
    | Debug ->
        Tui_dialogs.debug_panel ~theme ~color_enabled ~new_designs:(new_designs state)
          ~copied:state.debug_copied state.debug_entries
    | Usage -> Tui_dialogs.usage_panel ~theme ~color_enabled state.usage_lines
    | Usage_model ->
        Tui_dialogs.make_panel ~theme ~color_enabled ~title:"Usage" []
    | Rename ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Tui_dialogs.rename_title
          ~footer_actions:[ ("rename", "enter") ]
          [ state.rename_text ]
    | Secret ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:("Provide " ^ state.secret_name)
          ~footer_actions:[ ("save", "enter") ]
          [ String.make (String.length state.rename_text) '*' ]
    | Mcp_detail ->
        Tui_dialogs.make_panel ~theme ~color_enabled ~title:"MCP server" []
    | Highlights ->
        Tui_screens.highlights_panel ~theme ~color_enabled
          ~version:state.screens.highlights_version ~width:(width state)
          ~max_height:
            (Tui_screens.highlights_max_height
               ~terminal_height:(height state))
          ~offset:state.screen_scroll state.screens.highlights_items
    | Pair ->
        Tui_screens.pair_panel ~theme ~color_enabled ~width:(width state)
          state.screens.pair_load
    | Update ->
        Tui_screens.update_panel ~theme ~color_enabled
          ~active:state.update_active state.screens.update_state
    | Image_preview ->
        Tui_screens.image_panel ~theme ~color_enabled
          ~failed:state.image_failed ~index:state.image_index
          state.screens.images
    | Shell_output -> (
        match state.screens.shell_view with
        | Some view ->
            Tui_screens.shell_panel ~theme ~color_enabled
              ~command:view.Tui_screens.shell_command
              ~status:view.Tui_screens.shell_status
              ~output:view.Tui_screens.shell_output
              ~omitted:view.Tui_screens.shell_omitted
              ~error:view.Tui_screens.shell_error ~copied:state.shell_copied
              ~width:(width state)
              ~max_height:
                (Tui_screens.shell_height ~terminal_height:(height state))
              ~offset:state.screen_scroll ()
        | None ->
            Tui_dialogs.make_panel ~theme ~color_enabled
              ~title:Tui_screens.shell_title [ Tui_screens.shell_loading ])
    | Error_details -> (
        match state.screens.error_details with
        | Some details ->
            Tui_screens.error_panel ~theme ~color_enabled
              ~new_designs:(new_designs state)
              ~copied:state.error_copied ~width:(width state)
              ~offset:state.screen_scroll details
        | None ->
            Tui_dialogs.make_panel ~theme ~color_enabled ~title:"Error" [])
    | Go_upsell ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Tui_screens.go_upsell_title Tui_screens.go_upsell_body
    | Go_upsell_connect ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:state.go_connect_title
          [
            (match state.go_attempt with
             | Some _ -> "Waiting for authorization…"
             | None -> "Starting authorization…");
          ]
    | Btw ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Tui_screens.btw_title
          (state.btw_question
           :: String.split_on_char '\n' state.btw_answer)
    | Btw_prompt ->
        (* feature-plugins/prompt/btw.tsx: empty /btw opens
           dialog.prompt { title: "/btw", placeholder: "Ask
           anything" } (ui/dialog-prompt.tsx, medium) *)
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Tui_screens.btw_title
          ~footer_actions:[ ("submit", "enter") ]
          [ (if state.rename_text = "" then "Ask anything"
             else state.rename_text) ]
    | Worktree_name ->
        (* dialog-worktree-name.tsx *)
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Worktree.name_dialog_title
          ~footer_actions:
            [
              ( Worktree.name_dialog_generate_title
                  ~new_designs:(new_designs state),
                "tab" );
              ("submit", "enter");
            ]
          [ (if state.rename_text = "" then Worktree.name_dialog_placeholder
             else state.rename_text) ]
    | Goal_panel -> (
        match state.goal_view with
        | Some goal ->
            Tui_dialogs.make_panel ~theme ~color_enabled
              ~title:Tui_screens.goal_title
              ~footer_actions:
                (Tui_screens.goal_actions goal.goal_status)
              [ goal.goal_objective ]
        | None ->
            Tui_dialogs.make_panel ~theme ~color_enabled
              ~title:Tui_screens.goal_title [])
    | Execute_panel -> (
        match state.execute_view with
        | Some view ->
            Tui_dialogs.make_panel ~theme ~color_enabled
              ~title:Tui_screens.execute_title
              [ view.execute_status ]
        | None ->
            Tui_dialogs.make_panel ~theme ~color_enabled
              ~title:Tui_screens.execute_title [])
    | Alert ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:state.alert_title [ state.alert_message ]
    | Export_options ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Tui_screens.export_title []
    | Export_result ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:Tui_screens.export_result_title [ state.export_path ]
    | Workspace_changes ->
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:
            (Option.value state.workspace_changes_title
               ~default:Tui_screens.workspace_file_changes_title)
          [
            Option.value state.workspace_changes_message
              ~default:Tui_screens.workspace_file_changes_message;
          ]
    | Compact ->
        (* routes/session session.compact: confirm panel, enter runs
           the compaction admission through the caller *)
        let count = List.length (Session.history tui.Tui.session) in
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:"Compact session"
          ~footer_actions:[ ("compact", "enter") ]
          [
            Printf.sprintf "%d messages in this session" count;
            "Older context is summarized to free space.";
          ]
    | Diff ->
        (* feature-plugins/system/diff-viewer.tsx *)
        Tui_dialogs.make_panel ~theme ~color_enabled ~title:"Diff"
          (if state.screens.diff_lines = [] then
             [ "No changes to show" ]
           else state.screens.diff_lines)
    | Plugins ->
        (* feature-plugins/system/plugins.tsx *)
        Tui_dialogs.make_panel ~theme ~color_enabled ~title:"Plugins"
          ~footer_actions:
            [
              ("show internal", "ctrl+a");
              ("check for updates", "ctrl+u");
            ]
          (if state.screens.plugin_lines = [] then
             [ "No plugins installed" ]
           else state.screens.plugin_lines)
    | Stats ->
        (* feature-plugins/system/stats.tsx: usage poster lines,
           caller-fed stats first, session usage as fallback *)
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:"opencode / stats"
          (if state.screens.stats_lines <> [] then
             state.screens.stats_lines
           else if state.usage_lines <> [] then state.usage_lines
           else [ "No usage yet" ])
    | Open_new_worktree ->
        (* dialog-open.tsx creation DialogPrompt (large) *)
        let project_name =
          match state.open_view_project with
          | Some project_id ->
              List.find_opt
                (fun (p : Tui_screens.open_project) ->
                  p.project_id = Some project_id)
                state.screens.open_projects
              |> Option.fold ~none:None ~some:(fun (p : Tui_screens.open_project) -> p.name)
          | None -> None
        in
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:(Tui_screens.open_new_worktree_title project_name)
          ~size:Tui_dialog.Large
          ~footer_actions:[ ("submit", "enter") ]
          [
            (if state.rename_text = "" then
               Tui_screens.open_new_worktree_placeholder
             else state.rename_text);
            Tui_screens.open_new_worktree_description;
          ]
    | Terminal ->
        (* component/session-frame.tsx session.terminal /
           routes/session/composer/terminals-tab.tsx *)
        Tui_dialogs.make_panel ~theme ~color_enabled
          ~title:"New terminal"
          ~footer_actions:[ ("new terminal", "enter") ]
          (if state.screens.terminal_lines = [] then
             [ "+ New terminal" ]
           else state.screens.terminal_lines)
  in
  let panel =
    { panel with Tui_dialogs.new_designs = new_designs state }
  in
  { state with panel = Some (kind, panel); dialog = None }

(* DialogShellOutput (shell-tab.tsx select / mouse-up on a running
   shell entry; component/dialog-shell-output.tsx): command +
   status header, output tail page (last 64KiB, omitted marker),
   1s poll while open. The in-process shell job carries its output
   file path (tool_bash background register), so the tail read is
   bounded to the page size, never the whole file. *)
let shell_view_of_job (job : Background_jobs.job) =
  let output, omitted, error =
    match job.path with
    | None -> (Some "", false, None)
    | Some path -> (
        try
          let fd = Unix.openfile path [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
          Fun.protect
            ~finally:(fun () -> Unix.close fd)
            (fun () ->
              let size = (Unix.fstat fd).Unix.st_size in
              let start = max 0 (size - Tui_screens.shell_page_bytes) in
              ignore (Unix.lseek fd start Unix.SEEK_SET);
              let buffer = Bytes.create (size - start) in
              let rec fill offset =
                if offset < Bytes.length buffer then
                  let read =
                    Unix.read fd buffer offset (Bytes.length buffer - offset)
                  in
                  if read > 0 then fill (offset + read) else offset
                else offset
              in
              let length = fill 0 in
              ( Some (Bytes.sub_string buffer 0 length),
                start > 0,
                None ))
        with Unix.Unix_error (Unix.ENOENT, _, _) ->
          (None, false, Some Tui_screens.shell_missing)
        | Unix.Unix_error _ -> (None, false, Some Tui_screens.shell_retrying))
  in
  let exit_code =
    match List.assoc_opt "exit" !(job.notice_metadata) with
    | Some (Json.Number text) -> int_of_string_opt text
    | _ -> None
  in
  let status =
    match job.status with
    | Background_jobs.Running -> Tui_screens.Shell_running
    | Background_jobs.Cancelled -> Tui_screens.Shell_killed
    | Background_jobs.Completed | Background_jobs.Error_status ->
        Tui_screens.Shell_exited exit_code
  in
  {
    Tui_screens.shell_command = Option.value job.command ~default:"";
    shell_status = status;
    shell_output = output;
    shell_omitted = omitted;
    shell_error = error;
  }

let open_shell_output state job_id =
  let session_id = (tui state).Tui.session.Session.id in
  match Background_jobs.find session_id job_id with
  | Some job when job.kind = Background_jobs.Shell ->
      open_panel
        {
          state with
          screens =
            { state.screens with shell_view = Some (shell_view_of_job job) };
          shell_job = Some (job_id, Unix.gettimeofday ());
          shell_copied = None;
          screen_scroll = 0;
        }
        Shell_output
  | _ -> state

(* DialogUsage: structured limits open the DialogSelect; loading /
   signed-out / session lines keep the info panel. *)
(* --- feature dialog openers (caller-fed, original props) --- *)

let open_go_upsell ?reset state =
  open_panel
    { state with go_selected = "subscribe"; go_reset = reset }
    Go_upsell

let set_go_attempt state attempt =
  { state with go_attempt = attempt }

let open_go_upsell_connect ?title state =
  open_panel
    {
      state with
      go_attempt = None;
      go_connect_title =
        Option.value title ~default:"Connect an integration";
    }
    Go_upsell_connect

let open_btw state ~question ~answer =
  open_panel
    {
      state with
      btw_question = question;
      btw_answer = answer;
      btw_copied = false;
      screen_scroll = 0;
    }
    Btw

let open_btw_prompt state =
  open_panel { state with rename_text = ""; rename_cursor = 0 } Btw_prompt

(* showGoal: no goal -> info toast, else the dialog *)
let open_goal state goal =
  match goal with
  | None ->
      show_toast state
        (Tui_screens.toast_make ~variant:Tui_screens.Toast_info
           "No goal is set. Start one with /goal <objective>.")
  | Some goal ->
      open_panel { state with goal_view = Some goal; screen_scroll = 0 }
        Goal_panel

let set_goal state goal = { state with goal_view = goal }

(* goal.tsx rpc changed subscription: drain the mailbox and
   apply the current session's change at once (other sessions'
   are ignored), whether idle or mid-drive -- the drive ticker
   calls this every frame so footer/dialog track pause/clear/
   watchdog settles without waiting for the turn to end. *)
let apply_goal_changed state =
  let current = Session.id (tui state).Tui.session in
  List.fold_left
    (fun state (session_id, goal) ->
      if session_id = current then set_goal state goal else state)
    state (take_goal_changed ())

let open_execute state view =
  open_panel
    {
      state with
      execute_view = Some view;
      execute_copied = None;
      screen_scroll = 0;
    }
    Execute_panel

let set_execute state view = { state with execute_view = Some view }

let open_alert state ~title ~message =
  open_panel { state with alert_title = title; alert_message = message }
    Alert

(* DialogExportOptions.show(dialog, defaultThinking=true) *)
let open_export ?(default_thinking = true) state =
  open_panel
    {
      state with
      export_options =
        {
          Tui_screens.export_format = Tui_screens.Export_markdown;
          export_location = Tui_screens.Export_project;
          export_thinking = default_thinking;
          export_tools = true;
          export_sanitize = false;
          export_active = "markdown";
        };
      export_row = "format";
    }
    Export_options

let open_export_result state path =
  open_panel { state with export_path = path; export_copied = false }
    Export_result

let open_workspace_changes ?title ?message ?confirm state files =
  open_panel
    {
      state with
      workspace_changes = files;
      workspace_changes_active = "yes";
      workspace_changes_confirm =
        Option.value confirm ~default:("confirm", "enter");
      workspace_changes_title = title;
      workspace_changes_message = message;
      screen_scroll = 0;
    }
    Workspace_changes

let open_usage state =
  match state.usage_view with
  | Tui_dialogs.Usage_limits_view _ -> open_dialog state Usage_select
  | _ -> open_panel state Usage

(* agent.cycle (shift+tab) / agent.cycle.reverse: next/previous
   selectable agent in list order, wrapping; a current agent
   outside the list (hidden) cycles to the first (reverse: last).
   Empty list is a silent no-op (local.tsx move). *)
let cycle_agent_dir state direction =
  match state.agents with
  | [] -> (state, Continue)
  | agents ->
      let ids = List.map fst agents in
      let current = (tui state).Tui.agent in
      let rec next = function
        | [] -> List.hd ids
        | [ _ ] -> List.hd ids
        | id :: (following :: _ as rest) ->
            if id = current then following else next rest
      in
      let agent =
        if direction >= 0 then
          (* local.tsx: current() falls back to the first agent when
             the selected id is outside the list, so move(1) lands
             on the second. *)
          if List.mem current ids then next ids
          else match ids with _ :: second :: _ -> second | _ -> List.hd ids
        else
          let reversed = List.rev ids in
          if List.mem current ids then
            let rec prev = function
              | [] -> List.hd reversed
              | [ _ ] -> List.hd reversed
              | id :: (following :: _ as rest) ->
                  if id = current then following else prev rest
            in
            prev reversed
          else List.hd reversed
      in
      let app = state.live.app in
      let tui = { app.tui with Tui.agent } in
      ( sync_agent_color
          { state with live = { state.live with app = { app with tui } } },
        Agent_selected agent )

let cycle_agent state = cycle_agent_dir state 1

(* variant.cycle (ctrl+t, model-preference.ts cycleModelVariant):
   named variants in order, wrapping back to default (None). *)
let cycle_variant_value current variants =
  let named = List.filter (fun v -> v <> "default") variants in
  match named with
  | [] -> None
  | first :: _ -> (
      match current with
      | None -> Some first
      | Some value ->
          let rec next = function
            | [] -> None
            | [ _ ] -> None
            | id :: (following :: _ as rest) ->
                if id = value then Some following else next rest
          in
          if List.mem value named then next named else None)

let set_variant state variant =
  let app = state.live.app in
  let tui = { app.tui with Tui.variant } in
  {
    state with
    variant_current = variant;
    live = { state.live with app = { app with tui } };
  }

let cycle_variant state =
  if state.variants = [] then (state, Continue)
  else
    let variant = cycle_variant_value state.variant_current state.variants in
    (set_variant state variant, Variant_selected variant)


(* --- transcript scroll (routes/session scrollbox) ---
   Sticky-bottom scrollbox: scrolling away from the bottom
   unsticks (Some offset from the top), returning to the bottom
   re-sticks (None). Command steps (config/keybind.ts):
   session.page.up/down move viewport height/2,
   session.half.page.up/down height/4, session.line.up/down 1,
   session.first top, session.last bottom (toBottom). *)
let transcript_bottom_height ~width ~height state =
  (* autocomplete.tsx is position absolute above the prompt: it
     overlays the transcript and never moves the prompt box or
     its bottom border while typing *)
  let composer =
    List.length (Tui_sidebar.render_composer ~width state.composer)
  in
  let prompt_text =
    (prompt_visual ~prompt_width:width ~height state).pv_shown
  in
  (* prompt box (text + padding/metadata/border 4) + footer row
     + trailing pad row, matching content_lines_inner bottom *)
  composer + prompt_text + 4 + 1 + 1

(* Session column inner width: content_lines pads 2 each side
   (1 under width 44); transcript wraps at the inner width. *)
let transcript_inner_width state =
  let content = (layout state).content_width in
  let pad = if content < 44 then 1 else 2 in
  max 1 (content - (2 * pad))

let transcript_metrics state =
  let width = transcript_inner_width state in
  let height = height state in
  (* body window total includes the leading pad row *)
  let total =
    1
    + Tui_live.transcript_total ~diff_view:(diff_view_of_setting state)
        ~diff_wrap:(diff_wrap_of_setting state) ~width ~height state.live
  in
  let strip = if (layout state).tabs_horizontal then 1 else 0 in
  let view =
    max 1
      (height - strip
      - transcript_bottom_height ~width ~height state)
  in
  let max_offset = max 0 (total - view) in
  let offset =
    match state.transcript_offset with
    | None -> max_offset
    | Some offset -> max 0 (min offset max_offset)
  in
  (total, view, max_offset, offset)

let set_transcript_offset state offset =
  let _, _, max_offset, _ = transcript_metrics state in
  let offset = max 0 (min offset max_offset) in
  {
    state with
    transcript_offset =
      (if offset >= max_offset then None else Some offset);
  }

let move_transcript state delta =
  let _, _, _, offset = transcript_metrics state in
  set_transcript_offset state (offset + delta)

let transcript_first state = set_transcript_offset state 0

let transcript_last state = { state with transcript_offset = None }

(* jumpToMessage (routes/session): scroll the transcript so the
   message's first row is at the viewport top. Timeline/Fork
   onMove preview and Message Actions Jump to share this. *)
let message_line_offset state message_id =
  let width = transcript_inner_width state in
  let tui = tui state in
  let rec go offset = function
    | [] -> None
    | message :: rest ->
        if Message.id message = message_id then Some offset
        else
          let lines =
            Tui_message.message_lines ~color:tui.Tui.color_enabled
              ~theme:tui.Tui.theme ~frame:(state.live.frame / 2)
              ~thinking:
                (if tui.Tui.thinking_show then Tui_message.Show else Hide)
              ~verbosity:(Tui_message.verbosity_of_string tui.Tui.session_verbosity)
              ~grouping:
                (if tui.Tui.session_grouping_auto then Tui_message.Grouping_auto
                 else Tui_message.Grouping_none)
              ~markdown:
                (if tui.Tui.session_markdown_source then Tui_message.Source
                 else Tui_message.Rendered)
              ~expanded_groups:state.live.expanded_reasoning_groups
              ~diff_view:(diff_view_of_setting state)
              ~diff_wrap:(diff_wrap_of_setting state) ~width message
          in
          go (offset + List.length lines + 1) rest
  in
  go 0 (Session.history tui.Tui.session)

let jump_to_message state message_id =
  match message_line_offset state message_id with
  | Some offset -> set_transcript_offset state offset
  | None -> state

(* DialogTimeline/DialogFork onMove: preview the focused user
   message in the transcript behind the dialog. Full session
   (empty value) does not move. *)
let dialog_on_move state kind dialog =
  match kind with
  | Timeline | Fork -> (
      match Tui_dialog.selected_option dialog with
      | Some item when item.Tui_dialog.value <> "" ->
          jump_to_message state item.Tui_dialog.value
      | _ -> state)
  | Models -> (
      (* dialog-model.tsx favorite action title follows focus *)
      match Tui_dialog.selected_option dialog with
      | Some item ->
          let title =
            if item.Tui_dialog.footer = Some "*" then "unfavorite"
            else "favorite"
          in
          {
            state with
            dialog =
              Some
                ( Models,
                  {
                    dialog with
                    Tui_dialog.footer_actions =
                      List.map
                        (fun (name, key) ->
                          if key = "ctrl+f" then (title, key)
                          else (name, key))
                        dialog.Tui_dialog.footer_actions;
                  } );
          }
      | None -> state)
  | Settings -> (
      (* DialogSelectChoice footer + detail follow the focused
         setting; rebuild preserving filter/selection *)
      match Tui_dialog.selected_option dialog with
      | Some item -> (
          match int_of_string_opt item.Tui_dialog.value with
          | Some index
            when index >= 0 && index < List.length Tui_dialogs.settings ->
              let setting = List.nth Tui_dialogs.settings index in
              let tui = tui state in
              let fresh =
                Tui_dialogs.config_dialog ~theme:tui.Tui.theme
                  ~color_enabled:tui.Tui.color_enabled
                  ~new_designs:(new_designs state)
                  ~selected_id:(Tui_dialogs.setting_id setting)
                  ~stored:state.settings_stored ()
              in
              {
                state with
                dialog =
                  Some
                    ( Settings,
                      {
                        fresh with
                        Tui_dialog.filter = dialog.Tui_dialog.filter;
                        selected = dialog.Tui_dialog.selected;
                        navigated = dialog.Tui_dialog.navigated;
                      } );
              }
          | _ -> state)
      | None -> state)
  | Mcps -> (
      (* dialog-mcp.tsx footer title/error hint follow focus *)
      match Tui_dialog.selected_option dialog with
      | Some item ->
          {
            state with
            dialog =
              Some
                ( Mcps,
                  {
                    dialog with
                    Tui_dialog.footer_actions =
                      Tui_dialogs.mcp_footer_actions state.mcp_servers
                        (Some item.Tui_dialog.value);
                  } );
          }
      | None -> state)
  | Themes -> (
      (* dialog-theme-list.tsx: moving/filtering previews the
         theme live; esc restores the initial theme (dialog
         current), enter confirms and persists; clearing the
         filter restores the initial theme and selection *)
      match Tui_dialog.selected_option dialog with
      | Some item ->
          let state, _ = set_theme state item.Tui_dialog.value in
          { state with dialog = Some (Themes, dialog) }
      | None -> (
          match dialog.Tui_dialog.current with
          | Some initial ->
              let state, _ = set_theme state initial in
              let options = Tui_dialog.visible_options dialog in
              let rec find index = function
                | [] -> dialog.Tui_dialog.selected
                | (option : Tui_dialog.item) :: rest ->
                    if option.value = initial then index
                    else find (index + 1) rest
              in
              {
                state with
                dialog =
                  Some
                    ( Themes,
                      {
                        dialog with
                        Tui_dialog.selected = find 0 options;
                      } );
              }
          | None -> state))
  | _ -> state

(* Fork settle feeds (dialog-fork.tsx): pending spinner while
   forking, then navigate to the fork with the restored prompt
   in the composer and a success toast; failure clears with an
   error toast. The caller performs the fork effect. *)
let set_fork_pending state pending = { state with fork_pending = pending }

let fork_settled state session ~restored_prompt =
  let state = switch_session { state with fork_pending = false } session in
  let state =
    match restored_prompt with
    | Some text when text <> "" ->
        {
          state with
          input =
            {
              (Tui_input.create ~width:state.input.width ()) with
              text;
              cursor = String.length text;
            };
        }
    | _ -> state
  in
  show_toast state
    (Tui_screens.toast_make ~variant:Tui_screens.Toast_success
       ~duration_ms:4000 "Forked session")

let fork_failed state message =
  show_toast
    { state with fork_pending = false }
    (Tui_screens.toast_make ~variant:Tui_screens.Toast_error
       ~duration_ms:5000 message)

(* Revert settle (dialog-message.tsx): the restored prompt is
   appended to the composer only once the revert is staged. *)
let revert_settled state ~restored_prompt =
  match restored_prompt with
  | Some text when text <> "" ->
      let draft = state.input.text in
      let text = Tui_feature.append_prompt draft text in
      {
        state with
        input =
          {
            state.input with
            text;
            cursor = String.length text;
            mode = Tui_input.Normal;
          };
      }
  | _ -> state

let message_by_id state message_id =
  Session.history (tui state).Tui.session
  |> List.find_opt (fun message -> Message.id message = message_id)

(* --- terminal pane (component/terminal-pane.tsx) --- *)

let open_terminal_pane state ~title ~cols ~rows =
  let screen = Tui_feature.vt_create ~cols:(max 1 (cols - 2)) ~rows in
  (* applyTerminalTheme on mount *)
  Tui_feature.vt_apply_theme_palette screen (tui state).Tui.theme;
  {
    state with
    terminal_active = true;
    terminal_title = title;
    terminal_screen = Some screen;
    terminal_failure = None;
    panel = None;
    dialog = None;
  }

let close_terminal_pane state =
  { state with terminal_active = false; terminal_screen = None }

let feed_terminal state output =
  match state.terminal_screen with
  | Some screen ->
      Tui_feature.vt_feed screen output;
      (* checkpoint restore (RIS) reapplies the theme palette *)
      if Tui_feature.vt_palette screen = None then
        Tui_feature.vt_apply_theme_palette screen (tui state).Tui.theme;
      (match Tui_feature.vt_title screen with
       | Some title -> { state with terminal_title = title }
       | None -> state)
  | None -> state

let resize_terminal state ~cols ~rows =
  (match state.terminal_screen with
   | Some screen ->
       Tui_feature.vt_resize screen ~cols:(max 1 (cols - 2)) ~rows
   | None -> ());
  state

(* OSC query replies owed to the pty child *)
let drain_terminal_responses state =
  match state.terminal_screen with
  | Some screen -> Tui_feature.vt_drain_responses screen
  | None -> ""

let set_terminal_failure state failure =
  { state with terminal_failure = Some failure }

let set_terminal_entries state entries =
  { state with terminal_entries = entries }

(* --- plugins dialog effective entries --- *)

let plugin_entries state =
  state.screens.plugin_entries
  |> List.map (fun (entry : Tui_feature.plugin_entry) ->
         if entry.runtime = `Tui then
           match entry.id with
           | Some id when List.mem id state.plugin_disabled ->
               { entry with status = "inactive" }
           | Some _ when entry.status = "inactive" && entry.internal ->
               { entry with status = "active" }
           | _ -> entry
         else if List.mem entry.key state.plugin_updating then
           { entry with updating = true }
         else entry)
  |> Tui_feature.sort_plugin_entries

let visible_plugin_entries state =
  Tui_feature.visible_plugin_entries
    ~show_internal:state.plugin_show_internal (plugin_entries state)

(* plugins.tsx PluginsDialog: DialogSelect, dialog size large,
   title Plugins, search placeholder "Search", TUI/Server
   categories, failed gutter x + error footer, footerHints
   view error (enter, server error only) + show/hide internal
   (ctrl+a), actions check (ctrl+r) / view error (space, TUI) /
   toggle (return, TUI) / update (ctrl+u). *)
let plugin_display_target (entry : Tui_feature.plugin_entry) =
  (* source(): local paths through ui.format.path (home -> ~) *)
  let target = entry.target in
  match Sys.getenv_opt "HOME" with
  | Some home
    when home <> "" && String.length target > String.length home
         && String.sub target 0 (String.length home) = home
         && target.[String.length home] = '/' ->
      "~" ^ String.sub target (String.length home)
              (String.length target - String.length home)
  | _ -> target

let plugin_display_label entry =
  match entry.Tui_feature.id with
  | Some id -> id
  | None -> plugin_display_target entry

let plugins_dialog state ?filter ?selected () =
  let tui = tui state in
  let entries = visible_plugin_entries state in
  let selected =
    match selected with
    | Some index -> max 0 (min index (max 0 (List.length entries - 1)))
    | None -> 0
  in
  let focused = List.nth_opt entries selected in
  (* plugins.tsx actions + footerHints grouped by
     dialog-select.tsx: secondary (check for updates,
     show/hide internal) left, primary (view error space,
     enable/disable, update, view error enter) right *)
  let secondary =
    (if
       List.exists
         (fun (e : Tui_feature.plugin_entry) ->
           e.runtime = `Server && e.package_target <> None)
         (plugin_entries state)
     then
       [
         ( (if state.plugin_checking then "checking for updates"
            else "check for updates"),
           "ctrl+r" );
       ]
     else [])
    @ [
        ( (if state.plugin_show_internal then "hide" else "show")
          ^ " internal",
          "ctrl+a" );
      ]
  in
  let primary =
    (match focused with
     | Some entry when entry.runtime = `Tui && entry.error <> None ->
         [ ("view error", "space") ]
     | _ -> [])
    @ (match focused with
       | Some entry when entry.runtime = `Tui && entry.id <> None ->
           [
             ( (if entry.status = "active" then "disable" else "enable"),
               "enter" );
           ]
       | _ -> [])
    @ (match focused with
       | Some entry when Tui_feature.plugin_updatable entry ->
           [ ("update", "ctrl+u") ]
       | _ -> [])
    @
    match focused with
    | Some entry when entry.error <> None && entry.runtime <> `Tui ->
        [ ("view error", "enter") ]
    | _ -> []
  in
  let footer_actions = secondary @ primary
  in
  let options =
    List.map
      (fun (entry : Tui_feature.plugin_entry) ->
        Tui_dialog.make_item ~value:entry.key
          ~title:(plugin_display_label entry)
          ~category:(match entry.runtime with `Tui -> "TUI" | `Server -> "Server")
          ~search_text:(plugin_display_target entry)
          ?footer:
            (if entry.updating then Some "updating"
             else Tui_feature.plugin_footer entry)
          ~footer_danger:(entry.status = "failed")
          ?gutter:(if entry.status = "failed" then Some "x" else None)
          ())
      entries
  in
  let dialog =
    Tui_dialog.create ~theme:tui.Tui.theme
      ~color_enabled:tui.Tui.color_enabled ~kind:Tui_dialog.Commands
      ~title:"Plugins" ~title_placeholder:"Search"
      ~size:Tui_dialog.Large ~new_designs:(new_designs state) ~footer_actions
      ~footer_secondary:(List.length secondary) options
  in
  {
    dialog with
    Tui_dialog.filter = Option.value filter ~default:"";
    selected;
    navigated = selected <> 0 || filter <> None;
  }

let open_plugins_dialog ?selected state =
  let state =
    {
      state with
      plugin_detail = None;
      plugin_selected = Option.value selected ~default:0;
    }
  in
  {
    state with
    dialog =
      Some (Plugins_list, plugins_dialog state ?selected ());
    panel = None;
    footer_hover = None;
  }

(* plugins.tsx detail: DialogErrorDetails in the same large
   dialog; esc/onBack returns to the list. Context lines only
   feed copy/investigate, not the visible body. *)
let open_plugin_detail state entry index =
  let runtime = match entry.Tui_feature.runtime with `Tui -> "tui" | `Server -> "server" in
  let source = plugin_display_target entry in
  let details : Tui_screens.error_details =
    {
      error_title =
        (match entry.runtime with `Tui -> "TUI" | `Server -> "Server")
        ^ " plugin error";
      source = Some source;
      error = Option.value entry.error ~default:"Unknown plugin error";
      context =
        Some
          (Printf.sprintf "Plugin: %s\nStatus: failed\nRuntime: %s\nSource: %s"
             (plugin_display_label entry) runtime source);
      diagnostic_ref = entry.error_ref;
    }
  in
  open_panel
    {
      state with
      plugin_detail = Some entry;
      plugin_selected = index;
      error_copied = false;
      screen_scroll = 0;
      screens = { state.screens with error_details = Some details };
    }
    Error_details

(* Rebuild after move/filter/toggle so footerHints follow the
   focused entry (plugins.tsx focusedEntry memo); selection is
   preserved by entry key like DialogSelect preserveSelection. *)
let rebuild_plugins_dialog state dialog =
  let entries = visible_plugin_entries state in
  let selected_key =
    match Tui_dialog.selected_option dialog with
    | Some item -> Some item.Tui_dialog.value
    | None -> None
  in
  let selected =
    match selected_key with
    | Some key ->
        let rec find i = function
          | [] -> min dialog.Tui_dialog.selected
                    (max 0 (List.length entries - 1))
          | (entry : Tui_feature.plugin_entry) :: _
            when entry.key = key -> i
          | _ :: rest -> find (i + 1) rest
        in
        find 0 entries
    | None -> 0
  in
  {
    state with
    plugin_selected = selected;
    dialog =
      Some
        ( Plugins_list,
          plugins_dialog state ~filter:dialog.Tui_dialog.filter
            ~selected () );
    panel = None;
  }

let focused_plugin_entry state dialog =
  match Tui_dialog.selected_option dialog with
  | None -> None
  | Some item ->
      List.find_opt
        (fun (entry : Tui_feature.plugin_entry) ->
          entry.key = item.Tui_dialog.value)
        (plugin_entries state)

let set_plugin_checking state checking =
  { state with plugin_checking = checking }

let set_plugin_updating state keys = { state with plugin_updating = keys }

(* plugins.tsx toggle failure: registration state is unchanged,
   so the optimistic disabled flip rolls back. *)
let plugin_toggle_revert state id =
  let disabled =
    if List.mem id state.plugin_disabled then
      List.filter (fun x -> x <> id) state.plugin_disabled
    else id :: state.plugin_disabled
  in
  { state with plugin_disabled = disabled }


(* Admission-time revert commit (revert.ts commit on the next
   prompt): a staged revert truncates history at its boundary
   before the new prompt is appended, so the request never
   carries the reverted conversation. The TUI stages reverts on
   the session object (hooks use a throwaway deep state), so
   this is the commit point for the TUI path; server admission
   commits through Session_deep. *)
let commit_staged_revert (session : Session.t) =
  match session.Session.revert with
  | None -> ()
  | Some revert ->
      let history = Session.history session in
      let rec find index = function
        | [] -> None
        | message :: rest ->
            if Message.id message = revert.Session.messageID then Some index
            else find (index + 1) rest
      in
      (match find 0 history with
       | Some index ->
           session.Session.messages_rev <-
             List.rev (List.filteri (fun i _ -> i < index) history)
       | None -> ());
      session.Session.revert <- None;
      Session.touch session

(* typed /goal server command (parseSlashHead name goal) *)
let is_goal_command_text text =
  let trimmed = String.trim text in
  trimmed = "/goal"
  || (String.length trimmed > 6
      && String.sub trimmed 0 6 = "/goal "
      || String.length trimmed > 6
         && String.sub trimmed 0 5 = "/goal"
         && (trimmed.[5] = '\t' || trimmed.[5] = '\n'
            || trimmed.[5] = '\r'))

let admit_user ?id ?files ?time_created state text =
  let session = (tui state).Tui.session in
  commit_staged_revert session;
  let already =
    match id with
    | Some id ->
        Session.history session
        |> List.exists (fun message -> Message.id message = id)
    | None -> false
  in
  if not already then
    ignore
      (Session.add_message session
         (Message.user ?id ?time_created
            ?files:(Prompt_attach.files_json (Option.value files ~default:[]))
            text))

(* Admit a mid-turn prompt: pending entry for the UI (steer row /
   queued dock) plus host inbox admission, so a steer promotes
   before the next model call and a queue stays parked. *)
(* prompt/index.tsx commitModel: selection commits before the
   prompt admission, so a variant/model change lands its
   model-switched line ahead of the user message. *)
let commit_model_selection state =
  let tui = tui state in
  if tui.Tui.provider <> "" && tui.Tui.model <> "" then
    ignore
      (Session.switch_model tui.Tui.session
         {
           Message.id = tui.Tui.model;
           providerID = tui.Tui.provider;
           variant = tui.Tui.variant;
         })

let admit_pending ?(mentions = []) state ~delivery ~text ~files =
  commit_model_selection state;
  let entry =
    {
      pending_session_id = Session.id (tui state).Tui.session;
      pending_id = Message.create_id ();
      pending_text = text;
      pending_files = files;
      pending_mentions = mentions;
      pending_delivery = delivery;
      pending_admitted_at = Message.now_ms ();
    }
  in
  !pending_admit_hook entry;
  { state with queued = state.queued @ [ entry ]; transcript_offset = None }

(* Command dispatch: commands this layer can perform itself
   (dialogs, sidebar, composer, theme, exit, editor) are done;
   everything else is returned for the caller, as Tui_live does. *)
(* session.child.first: open the composer on the subagents tab
   with the current root's descendant sessions (family tree from
   the sessions snapshot); pressing again closes it outside a
   child session (routes/session/index.tsx). *)
let open_subagents_composer state =
  let session = (tui state).Tui.session in
  if state.composer.open_ && session.Session.parentID = None then
    ( { state with composer = { state.composer with open_ = false } },
      Continue )
  else
    let parent_of id =
      match
        List.find_opt
          (fun (e : Tui_dialog.session_entry) -> e.id = id)
          state.sessions
      with
      | Some entry -> entry.parent_id
      | None -> if id = Session.id session then session.parentID else None
    in
    let rec root_of id =
      match parent_of id with Some parent -> root_of parent | None -> id
    in
    let root = root_of (Session.id session) in
    let descendants =
      List.filter
        (fun (e : Tui_dialog.session_entry) ->
          e.id <> root && root_of e.id = root && not e.archived)
        state.sessions
    in
    let labels =
      List.map
        (fun (e : Tui_dialog.session_entry) ->
          (match e.gutter with Some g -> g ^ " " | None -> "") ^ e.title)
        descendants
    in
    let ids = List.map (fun (e : Tui_dialog.session_entry) -> e.id) descendants in
    (* routes/session/index.tsx openingTab: busyTab(busyCounts) --
       a running clone shell opens on Shell, a script on Scripts,
       subagents first while one runs (child sessions always
       Subagents). *)
    let active_tab =
      if session.Session.parentID <> None then Tui_sidebar.Subagents
      else
        Tui_sidebar.busy_tab
          ~scripts:(List.length (running_script_jobs state))
          ~subagents:
            (List.length
               (List.filter
                  (fun id ->
                    Background_jobs.list id
                    |> List.exists (fun (job : Background_jobs.job) ->
                           job.status = Running))
                  ids))
          ~shells:(List.length (running_shell_jobs state))
    in
    {
      state with
      composer =
        {
          state.composer with
          open_ = true;
          active_tab;
            entries =
              (Tui_sidebar.Subagents, labels)
              :: List.filter
                   (fun (tab, _) -> tab <> Tui_sidebar.Subagents)
                   state.composer.entries;
            entry_ids =
              (Tui_sidebar.Subagents, ids)
              :: List.filter
                   (fun (tab, _) -> tab <> Tui_sidebar.Subagents)
                   state.composer.entry_ids;
            selected = 0;
          };
      }
      |> fun state ->
      ( { state with composer = composer_with_live_jobs state },
        Continue )

(* Rich media galleries (component/media/model.ts
   collectSessionMedia, prompt/index.tsx draftMedia/
   imageAttachments, routes/session/gallery.ts). The two
   commands are distinct: prompt.images.view shows the draft's
   attachments (legacy DialogImagePreview without rich_media,
   the fullscreen viewer with it); session.media.view shows the
   session gallery and is disabled without rich_media
   (galleryMessages returns []), opening at the last item
   (viewerMedia). <leader>i is shared: the prompt layer has
   priority 1, so the draft wins when it has attachments. *)

let rich_media state =
  state.screens.experiments_flag_enabled "rich_media"

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

(* prompt/attachment.ts deduplicatePromptImages: same
   name/description/mention + same data:image payload once *)
let dedup_draft_files (files : Tui_input.file_chip list) =
  if List.length files < 2 then files
  else
    let seen = ref [] in
    List.filter
      (fun (f : Tui_input.file_chip) ->
        if starts_with "data:image/" f.uri then
          let key =
            ( Option.value f.name ~default:"",
              f.label,
              f.uri )
          in
          if List.mem key !seen then false
          else begin
            seen := key :: !seen;
            true
          end
        else true)
      files

(* prompt/index.tsx imageAttachments (legacy): draft data:image *)
let draft_images state =
  dedup_draft_files state.input.files
  |> List.filter (fun (f : Tui_input.file_chip) ->
         starts_with "data:image/" f.uri)
  |> List.map (fun (f : Tui_input.file_chip) ->
         { Tui_screens.uri = f.uri; mention = Some f.label })

(* prompt/index.tsx draftMedia (rich): image/video draft files
   with a data: uri, a local path, or a file: uri *)
let draft_media state =
  dedup_draft_files state.input.files
  |> List.mapi (fun index (f : Tui_input.file_chip) -> (index, f))
  |> List.filter_map (fun (index, (f : Tui_input.file_chip)) ->
         let mime =
           if starts_with "data:" f.uri then
             match String.index_opt f.uri ';' with
             | Some i -> String.sub f.uri 5 (i - 5)
             | None -> (
                 match String.index_opt f.uri ',' with
                 | Some i -> String.sub f.uri 5 (i - 5)
                 | None -> "")
           else
             Option.value
               (Tui_screens.media_mime_of_name
                  (Option.value f.path ~default:f.uri))
               ~default:""
         in
         let kind = Tui_screens.media_kind_of ~mime ?name:f.name () in
         if
           kind = Tui_screens.Media_other
           || not
                (starts_with "data:" f.uri || f.path <> None
                || starts_with "file:" (String.lowercase_ascii f.uri))
         then None
         else
           Some
             (Tui_screens.media_make
                ~id:("draft:" ^ f.label ^ ":" ^ string_of_int index)
                ~kind ~mime ?name:f.name ?path:f.path
                ~mention:f.label f.uri))

let json_string fields key =
  match List.assoc_opt key fields with
  | Some (Message.String value) -> Some value
  | _ -> None

let json_mention fields =
  match List.assoc_opt "mention" fields with
  | Some (Message.Object mention) -> json_string mention "text"
  | Some (Message.String text) -> Some text
  | _ -> None

(* model.ts mentionedVideos, simplified to the spans that name a
   playable file plainly: backtick/quote/link-target/word tokens
   ending .mp4/.mov/.m4v, resolved against the session directory
   (~/ against $HOME), kept only when the file exists *)
let mentioned_videos ~directory text =
  let home = Option.value (Sys.getenv_opt "HOME") ~default:"" in
  let tokens =
    text
    |> String.split_on_char '\n'
    |> List.filter (fun line ->
           let lower = String.lowercase_ascii line in
           List.exists
             (fun ext ->
               let rec find i =
                 i + String.length ext <= String.length lower
                 && (String.sub lower i (String.length ext) = ext
                    || find (i + 1))
               in
               find 0)
             [ ".mp4"; ".mov"; ".m4v" ])
    |> List.concat_map (fun line ->
           String.split_on_char ' ' line
           |> List.concat_map (String.split_on_char '\t'))
  in
  let clean token =
    let token =
      String.trim token
      |> String.map (fun c ->
             if c = '`' || c = '"' || c = '\'' || c = '(' || c = ')'
                || c = '[' || c = ']'
             then ' '
             else c)
      |> String.trim
    in
    (* link target ](path) and key=value spellings *)
    let token =
      match String.rindex_opt token '(' with
      | Some i -> String.sub token (i + 1) (String.length token - i - 1)
      | None -> token
    in
    let token =
      match String.index_opt token '=' with
      | Some i
        when i > 0
             && String.for_all
                  (fun c ->
                    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                    || (c >= '0' && c <= '9') || c = '_' || c = '-')
                  (String.sub token 0 i) ->
          String.sub token (i + 1) (String.length token - i - 1)
      | _ -> token
    in
    let rec strip_end token =
      let n = String.length token in
      if n > 0 && List.mem token.[n - 1] [ '.'; ','; ';'; ':'; '!'; '?'; '*' ]
         && not
              (n >= 4
              && List.exists
                   (Filename.check_suffix (String.lowercase_ascii token))
                   [ ".mp4"; ".mov"; ".m4v" ])
      then strip_end (String.sub token 0 (n - 1))
      else token
    in
    strip_end token
  in
  tokens
  |> List.map clean
  |> List.filter (fun token ->
         token <> ""
         && (not (String.contains token '*' || String.contains token '?'))
         && List.exists
              (Filename.check_suffix (String.lowercase_ascii token))
              [ ".mp4"; ".mov"; ".m4v" ])
  |> List.filter_map (fun token ->
         let file =
           if starts_with "file:" (String.lowercase_ascii token) then
             Some
               (Tui_screens.media_percent_decode
                  (String.sub token 5 (String.length token - 5)
                  |> fun rest ->
                  if starts_with "//" rest then
                    match String.index_opt (String.sub rest 2 (String.length rest - 2)) '/' with
                    | Some i ->
                        String.sub rest (2 + i) (String.length rest - 2 - i)
                    | None -> rest
                  else rest))
           else if
             String.contains token ':'
             && not
                  (String.length token >= 3 && token.[1] = ':'
                  && (token.[2] = '/' || token.[2] = '\\'))
           then None (* another scheme names no server file *)
           else if starts_with "~/" token && home <> "" then
             Some (Filename.concat home (String.sub token 2 (String.length token - 2)))
           else if Filename.is_relative token then
             Some (Filename.concat directory token)
           else Some token
         in
         match file with
         | Some file when Sys.file_exists file ->
             Option.map
               (fun mime -> (file, mime))
               (Tui_screens.media_mime_of_name file)
         | _ -> None)
  |> List.fold_left
       (fun acc entry ->
         if List.mem_assoc (fst entry) acc then acc else acc @ [ entry ])
       []

(* model.ts collectSessionMedia over galleryMessages: rich only,
   queued and reverted-away messages hidden *)
let session_gallery state =
  if not (rich_media state) then []
  else
    let session = (tui state).Tui.session in
    let directory = session.Session.location.directory in
    let queued_ids = List.map (fun p -> p.pending_id) state.queued in
    let revert_id =
      Option.map (fun r -> r.Session.messageID) session.Session.revert
    in
    Session.history session
    |> List.filter (fun message ->
           (not (List.mem (Message.id message) queued_ids))
           && (match revert_id with
               | None -> true
               | Some revert -> Message.id message < revert))
    |> List.concat_map (function
         | Message.User { base; files = Some files; _ } ->
             (* deduplicateVisibleImages + item(): other kinds out *)
             let seen = ref [] in
             files
             |> List.mapi (fun index file -> (index, file))
             |> List.filter_map (fun (index, file) ->
                    match file with
                    | Message.Object fields -> (
                        let mime =
                          Option.value (json_string fields "mime") ~default:""
                        in
                        let name = json_string fields "name" in
                        let mention = json_mention fields in
                        let uri =
                          match json_string fields "uri" with
                          | Some uri -> Some uri
                          | None ->
                              Option.map
                                (fun data ->
                                  "data:" ^ mime ^ ";base64," ^ data)
                                (json_string fields "data")
                        in
                        let source =
                          match List.assoc_opt "source" fields with
                          | Some (Message.Object source)
                            when json_string source "type" = Some "uri" -> (
                              match json_string source "uri" with
                              | Some uri
                                when starts_with "file:"
                                       (String.lowercase_ascii uri) ->
                                  Some uri
                              | _ -> None)
                          | _ -> None
                        in
                        let source_type =
                          match List.assoc_opt "source" fields with
                          | Some (Message.Object source) ->
                              json_string source "type"
                          | _ -> None
                        in
                        match uri with
                        | None -> None
                        | Some uri ->
                            let duplicate =
                              starts_with "image/" mime
                              && source_type = Some "inline"
                              && mention <> None
                              &&
                              let key =
                                ( mime,
                                  Option.value name ~default:"",
                                  Option.value mention ~default:"",
                                  uri )
                              in
                              if List.mem key !seen then true
                              else begin
                                seen := key :: !seen;
                                false
                              end
                            in
                            if duplicate then None
                            else
                              let kind =
                                Tui_screens.media_kind_of ~mime ?name ()
                              in
                              if kind = Tui_screens.Media_other then None
                              else
                                Some
                                  (Tui_screens.media_make
                                     ~id:
                                       (Printf.sprintf "%s:file:%d" base.id
                                          index)
                                     ~kind ~mime ?name ?source ?mention uri))
                    | _ -> None)
         | Message.Assistant { base; content; time_completed; _ } ->
             let named = ref [] in
             let text_index = ref (-1) in
             content
             |> List.concat_map (function
                  | Message.Text { text; _ } ->
                      incr text_index;
                      if time_completed = None then []
                      else
                        mentioned_videos ~directory text
                        |> List.mapi (fun index (file, mime) ->
                               (index, file, mime))
                        |> List.filter_map (fun (index, file, mime) ->
                               if List.mem file !named then None
                               else begin
                                 named := file :: !named;
                                 Some
                                   (Tui_screens.media_make
                                      ~id:
                                        (Printf.sprintf "%s:text:%d:%d"
                                           base.id !text_index index)
                                      ~kind:Tui_screens.Media_video ~mime
                                      ~name:(Filename.basename file)
                                      ~path:file
                                      ("file://" ^ file))
                               end)
                  | Message.Tool { id; state = tool_state; _ } ->
                      (* toolDisplayContent: completed and error
                         states carry content; an emptied data:
                         uri (payload dropped) is skipped *)
                      let contents =
                        match tool_state with
                        | Message.Completed { content; _ } -> content
                        | Message.Error { content = Some content; _ } ->
                            content
                        | _ -> []
                      in
                      contents
                      |> List.mapi (fun index content -> (index, content))
                      |> List.filter_map (function
                           | index, Message.ToolFile { uri; mime; name }
                             when (starts_with "data:" uri
                                  && not (Filename.check_suffix uri ","))
                                  || starts_with "media:" uri ->
                               let kind =
                                 Tui_screens.media_kind_of ~mime ?name ()
                               in
                               if kind = Tui_screens.Media_other then None
                               else
                                 Some
                                   (Tui_screens.media_make
                                      ~id:
                                        (Printf.sprintf "%s:tool:%s:%d"
                                           base.id id index)
                                      ~kind ~mime ?name ?mention:name uri)
                           | _ -> None)
                  | _ -> [])
         | Message.Synthetic { base; text; _ } ->
             (* finished image-generation notice: "Saved image:
                <abs path> (<model>)." *)
             let metadata = base.metadata in
             let field key =
               Option.bind metadata (fun fields ->
                   match List.assoc_opt key fields with
                   | Some (Message.String value) -> Some value
                   | _ -> None)
             in
             if
               field "source" <> Some "experimental_image_generate"
               || field "state" <> Some "completed"
             then []
             else
               let prefix = "Saved image: " in
               let rec find i =
                 if i + String.length prefix > String.length text then None
                 else if String.sub text i (String.length prefix) = prefix
                 then Some (i + String.length prefix)
                 else find (i + 1)
               in
               (match find 0 with
                | None -> []
                | Some start -> (
                    let rest =
                      String.sub text start (String.length text - start)
                    in
                    (* up to " (<model>)." *)
                    let rec cut i =
                      if i + 2 >= String.length rest then None
                      else if
                        rest.[i] = ' ' && rest.[i + 1] = '('
                      then Some (String.sub rest 0 i)
                      else cut (i + 1)
                    in
                    match cut 0 with
                    | Some file
                      when Filename.is_relative file = false
                           || (String.length file >= 3 && file.[1] = ':') ->
                        [
                          Tui_screens.media_make
                            ~id:(base.id ^ ":generated")
                            ~kind:Tui_screens.Media_image
                            ~mime:
                              (Option.value
                                 (Tui_screens.media_mime_of_name file)
                                 ~default:"image/png")
                            ~name:(Tui_screens.media_basename file)
                            ~path:file ("file://" ^ file);
                        ]
                    | _ -> []))
         | _ -> [])

let open_media_viewer state items index ?(playing = true) ?(position = 0.)
    ?(muted = false) ?(volume = 1.) ?(loop = false) () =
  match items with
  | [] -> (state, Continue)
  | _ ->
      (* dialog.clear() before openViewer; the pip keeps playing
         underneath in the original and pauses while covered *)
      ( open_panel
          {
            (close_dialog state) with
            media_items = items;
            media_viewer = true;
            media_info = false;
            media_keys = false;
            media_keys_scroll = 0;
            media_osd = None;
            media_playing = playing;
            media_position = position;
            media_duration = 0.;
            media_muted = muted;
            media_volume = volume;
            media_loop = loop;
            media_zoom = 1.;
            image_index =
              Tui_screens.image_clamp_index ~count:(List.length items) index;
            image_failed = false;
          }
          Image_preview,
        Continue )

let open_prompt_images state =
  if rich_media state then open_media_viewer state (draft_media state) 0 ()
  else
    match draft_images state with
    | [] -> (state, Continue)
    | images ->
        ( open_panel
            {
              state with
              screens = { state.screens with images };
              media_viewer = false;
              image_index = 0;
              image_failed = false;
            }
            Image_preview,
          Continue )

let open_session_media state =
  let items, index = Tui_screens.media_viewer_items (session_gallery state) in
  open_media_viewer state items index ()

(* viewer.tsx pip(): only a playable video moves to pip,
   carrying time/playing/muted/volume/loop *)
let media_to_pip state =
  match List.nth_opt state.media_items state.image_index with
  | Some item when Tui_screens.media_is_playable item ->
      ( {
          (close_dialog state) with
          media_viewer = false;
          pip_item = Some item;
          pip_playing = state.media_playing;
          pip_position = state.media_position;
          pip_duration = state.media_duration;
          pip_muted = state.media_muted;
          pip_volume = state.media_volume;
          pip_loop = state.media_loop;
          pip_moved = None;
        },
        Continue )
  | _ -> (state, Continue)

(* pip.tsx expand(): closePip + openViewer([item], 0, playback) *)
let pip_expand state =
  match state.pip_item with
  | None -> (state, Continue)
  | Some item ->
      let state = { state with pip_item = None } in
      open_media_viewer state [ item ] 0 ~playing:state.pip_playing
        ~position:state.pip_position ~muted:state.pip_muted
        ~volume:state.pip_volume ~loop:state.pip_loop ()

(* local.tsx model.cycle / cycleFavorite: walk the recent /
   favorite preference order (recent_rank / favorite_rank on the
   model entries), wrapping; unknown current starts at an end. *)
let cycle_model state ~favorite direction =
  let ranked =
    state.models
    |> List.filter_map (fun (m : Tui_dialog.model_entry) ->
           let rank =
             if favorite then m.favorite_rank else m.recent_rank
           in
           Option.map (fun rank -> (rank, m)) rank)
    |> List.sort (fun (a, _) (b, _) -> compare a b)
    |> List.map snd
  in
  match ranked with
  | [] ->
      if favorite then
        ( show_toast state
            (Tui_screens.toast_make ~variant:Tui_screens.Toast_info
               ~duration_ms:3000
               "Add a favorite model to use this shortcut"),
          Continue )
      else (state, Continue)
  | _ ->
      let tui = tui state in
      let current =
        ranked
        |> List.mapi (fun i m -> (i, m))
        |> List.find_opt (fun (_, (m : Tui_dialog.model_entry)) ->
               m.provider_id = tui.Tui.provider
               && m.model_id = tui.Tui.model)
        |> Option.map fst
      in
      let count = List.length ranked in
      let next =
        match current with
        | None -> if direction = 1 then 0 else count - 1
        | Some index -> (index + direction + count) mod count
      in
      let entry = List.nth ranked next in
      let value = entry.provider_id ^ "/" ^ entry.model_id in
      let variants =
        Option.value (List.assoc_opt value state.model_variants) ~default:[]
      in
      let variant =
        match
          Model_preference.resolve_variant (Model_preference.load ())
            {
              Model_preference.provider_id = entry.provider_id;
              model_id = entry.model_id;
            }
        with
        | Some v when List.mem v variants -> Some v
        | _ -> None
      in
      let app = state.live.app in
      let tui =
        {
          app.tui with
          Tui.provider = entry.provider_id;
          model = entry.model_id;
          variant;
          model_label = entry.name;
          provider_label = entry.provider_name;
        }
      in
      ( close_dialog
          {
            state with
            variants;
            variant_current = variant;
            live = { state.live with app = { app with tui } };
          },
        Model_selected value )

let rec dispatch_command state command =
  if
    String.length command > 8 && String.sub command 0 8 = "setting:"
  then
    (* command-palette.tsx setting onSelect: replace with
       DialogConfig current=<setting id> *)
    ( open_dialog
        {
          state with
          settings_current =
            Some (String.sub command 8 (String.length command - 8));
        }
        Settings,
      Continue )
  else
  match command with
  | "app.exit" -> (state, Exit)
  | "app.debug" ->
      toggle_debug_fps ();
      (state, Continue)
  | "session.new" | "session.clear" ->
      let current = (tui state).Tui.session in
      let fresh =
        Session.create_new ~projectID:current.Session.projectID
          ~location:current.Session.location ()
      in
      (switch_session state fresh, Continue)
  | "session.timeline" -> (open_dialog state Timeline, Continue)
  | "session.fork" -> (open_dialog state Fork, Continue)
  | "session.undo" ->
      (* session.undo: stage a revert at the last user message
         before the current boundary (repeated undo walks back),
         restoring its prompt to the composer. The truncation
         itself commits at the next prompt admission. *)
      if is_running state then (state, Continue)
      else
        let session = (tui state).Tui.session in
        let history = Session.history session in
        let boundary =
          match session.Session.revert with
          | None -> List.length history
          | Some revert ->
              let rec find index = function
                | [] -> List.length history
                | message :: rest ->
                    if Message.id message = revert.Session.messageID then index
                    else find (index + 1) rest
              in
              find 0 history
        in
        let rec last_user index = function
          | [] -> None
          | message :: rest ->
              if index >= boundary then None
              else
                match last_user (index + 1) rest with
                | Some _ as found -> found
                | None ->
                    if Message.type_name message = "user" then Some message
                    else None
        in
        (match last_user 0 history with
         | None ->
             ( show_toast state
                 (Tui_screens.toast_make ~duration_ms:3000
                    ~variant:Tui_screens.Toast_error "Nothing to undo"),
               Continue )
         | Some message ->
             session.Session.revert <-
               Some
                 {
                   Session.messageID = Message.id message;
                   partID = None;
                   snapshot = None;
                   files = None;
                 };
             Session.touch session;
             ( revert_settled state
                 ~restored_prompt:(Tui_feature.restored_prompt_text message),
               Continue ))
  | "session.redo" ->
      (* session.redo: clear the staged revert; the restored
         prompt leaves the composer so resubmitting cannot
         duplicate it against the restored history *)
      let session = (tui state).Tui.session in
      (match session.Session.revert with
       | None -> (state, Continue)
       | Some revert ->
           let restored =
             Session.history session
             |> List.find_opt (fun message ->
                    Message.id message = revert.Session.messageID)
             |> Option.map Tui_feature.restored_prompt_text
             |> Option.join
           in
           session.Session.revert <- None;
           Session.touch session;
           let state =
             match restored with
             | Some text when String.trim state.input.Tui_input.text = text ->
                 {
                   state with
                   input =
                     Tui_input.create ~width:state.input.Tui_input.width ();
                 }
             | _ -> state
           in
           (state, Continue))
  | "session.compact" ->
      (* routes/session session.compact: no confirm panel;
         optimistic pending compaction row, duplicate gesture
         suppressed while one is already queued *)
      if compaction_queued_visible state then (state, Continue)
      else
        let session = (tui state).Tui.session in
        ( {
            state with
            compaction_queued =
              Some
                ( Session.id session,
                  List.length (Session.history session) );
          },
          Command "session.compact" )
  | "diff.open" ->
      (* deactivated feature plugin: its command/slot is gone *)
      if List.mem "opencode.diff" state.plugin_disabled then
        (state, Continue)
      else (open_panel state Diff, Continue)
  | "plugins.list" -> (open_plugins_dialog state, Continue)
  | "stats.open" ->
      if List.mem "opencode.stats" state.plugin_disabled then
        (state, Continue)
      else (open_panel state Stats, Continue)
  | "session.terminal" ->
      ( open_panel
          {
            state with
            screen_scroll = List.length state.terminal_entries;
          }
          Terminal,
        Continue )
  | "terminal.toggle" ->
      if state.terminal_active then (close_terminal_pane state, Continue)
      else (open_panel state Terminal, Continue)
  | "terminal.close" -> (close_terminal_pane state, Continue)
  | "terminal.select" ->
      (* session-frame terminal.select: show the terminal list *)
      ( open_panel
          {
            state with
            screen_scroll = List.length state.terminal_entries;
          }
          Terminal,
        Continue )
  | "terminal.suspend" -> (state, Command "terminal.suspend")
  | "session.media.view" -> open_session_media state
  | "prompt.images.view" -> open_prompt_images state
  | "media.pip.expand" ->
      (* pip.tsx registers these only while a pip is mounted *)
      pip_expand state
  | "media.pip.toggle" ->
      if state.pip_item = None then (state, Continue)
      else
        ( {
            state with
            pip_playing = not state.pip_playing;
            pip_position =
              (if
                 (not state.pip_playing) && state.pip_duration > 0.
                 && state.pip_position >= state.pip_duration
               then 0.
               else state.pip_position);
          },
          Continue )
  | "media.pip.close" -> ({ state with pip_item = None }, Continue)
  | "session.queued_prompts" ->
      if queued_for_current state = [] then (state, Continue)
      else (open_dialog state Queued_prompts, Continue)
  | "model.cycle_recent" -> cycle_model state ~favorite:false 1
  | "model.cycle_recent_reverse" -> cycle_model state ~favorite:false (-1)
  | "model.cycle_favorite" -> cycle_model state ~favorite:true 1
  | "model.cycle_favorite_reverse" -> cycle_model state ~favorite:true (-1)
  | "session.messages_last_user" ->
      (* routes/session: jump to the most recent user message
         with non-empty text *)
      let target =
        Session.history (tui state).Tui.session
        |> List.rev
        |> List.find_opt (fun m ->
               Message.type_name m = "user"
               && String.trim (Message.text_of m) <> "")
      in
      (match target with
       | Some message ->
           (close_dialog (jump_to_message state (Message.id message)), Continue)
       | None -> (state, Continue))
  | "session.find" ->
      (* routes/session: enabled only with the session-find
         experiment; disabled command is swallowed silently *)
      if state.screens.experiments_flag_enabled "session-find" then
        (set_toast state (Some "Find in session"), Continue)
      else (state, Continue)
  | "command.palette.show" -> (open_dialog state Palette, Continue)
  | "model.list" ->
      (open_dialog { state with model_integration = None; model_discover_until = None } Models, Continue)
  | "agent.list" -> (open_dialog state Agents, Continue)
  | "session.list" -> (open_dialog state Sessions, Continue)
  | "theme.switch" -> (open_dialog state Themes, Continue)
  | "provider.connect" ->
      (open_dialog state Connect, Connect_selected "")
  | "docs.open" -> (state, Open_url "https://opencode.ai/docs")
  | "app.console" ->
      toggle_console ();
      (close_dialog state, Continue)
  | "service.restart" -> (state, Command "service.restart")
  | "location.reload" -> (state, Command "location.reload")
  | "session.aside" ->
      if is_home state then
        ( show_toast state
            (Tui_screens.toast_make ~variant:Tui_screens.Toast_warning
               "Open a session first"),
          Continue )
      else (open_btw_prompt state, Continue)
  | "prompt.queue" ->
      (* prompt/index.tsx submit("queue"): shell mode, exit words
         and slash commands cannot be queued *)
      let text = String.trim state.input.Tui_input.text in
      if text = "" then (state, Continue)
      else if
        state.input.Tui_input.mode = Tui_input.Shell
        || text = "exit" || text = "quit" || text = ":q"
        || (String.length text > 1 && text.[0] = '/'
            && Tui_slash.resolve
                 (match String.index_opt text ' ' with
                  | Some i -> String.sub text 1 (i - 1)
                  | None -> String.sub text 1 (String.length text - 1))
               <> None)
      then
        ( show_toast state
            (Tui_screens.toast_make ~variant:Tui_screens.Toast_warning
               "This prompt cannot be queued"),
          Continue )
      else
        (* server commands are queueable (autocomplete queueable):
           session.command with delivery queue admits the
           expanded prompt text parked until the turn ends *)
        let expanded =
          if String.length text > 1 && text.[0] = '/' then
            let body = String.sub text 1 (String.length text - 1) in
            let name, raw_args =
              match String.index_opt body ' ' with
              | Some i ->
                  ( String.sub body 0 i,
                    String.sub body (i + 1)
                      (String.length body - i - 1) )
              | None -> (body, "")
            in
            match
              !server_command_hook
                ~session_id:(Session.id (tui state).Tui.session)
                ~name ~args:raw_args
            with
            | Some (Ok (Some expanded)) -> `Text expanded
            | Some (Ok None) -> `Handled
            | Some (Error message) -> `Error message
            | None -> `Text text
          else `Text text
        in
        (match expanded with
        | `Handled -> (state, Continue)
        | `Error message ->
            ( show_toast state
                (Tui_screens.toast_make ~title:"Failed to run command"
                   ~variant:Tui_screens.Toast_error message),
              Continue )
        | `Text text -> begin
        let files = state.input.Tui_input.files in
        let state =
          admit_pending ~mentions:state.input.Tui_input.mentions state
            ~delivery:Queue ~text ~files
        in
        let state =
          { state with
            input = Tui_input.create ~width:state.input.Tui_input.width ();
          }
        in
        if is_running state then (state, Continue)
        else begin
          (* idle boundary: the queued prompt is picked up at
             once (inbox plan reach "input") *)
          let entry = List.hd (List.rev state.queued) in
          if not (is_goal_command_text text) then
            admit_user ~id:entry.pending_id ~files
              ~time_created:entry.pending_admitted_at state text;
          let live = Tui_live.begin_turn state.live text in
          ({ state with live }, Submit text)
        end
        end)
  | "session.tab.close" | "session.tab.reopen" ->
      let key =
        if command = "session.tab.close" then Tui_sidebar.Leader_w
        else Tui_sidebar.Ctrl_shift_t
      in
      let tabs, action = Tui_sidebar.step_tabs state.tabs key in
      let state = { state with tabs } in
      (match action with
       | Tui_sidebar.Activate session_id ->
           (state, Activate_session session_id)
       | Tui_sidebar.Reopened session_id ->
           (state, Activate_session session_id)
       | Tui_sidebar.Closed session_id ->
           (state, Command ("session.tab.closed:" ^ session_id))
       | Tui_sidebar.No_tab_action -> (state, Continue))
  | "variant.cycle" -> cycle_variant state
  | "variant.list" ->
      if state.variants = [] then
        ( show_toast state
            (Tui_screens.toast_make ~title:"No variants available"
               ~variant:Tui_screens.Toast_info
               "The current model does not support any variants."),
          Continue )
      else (open_dialog state Variants, Continue)
  | "mcp.list" -> (open_dialog state Mcps, Continue)
  | "prompt.skills" -> (open_dialog state Skills, Continue)
  | "opencode.settings" -> (open_dialog state Settings, Continue)
  | "open.menu" -> (open_dialog state Open, Continue)
  | "session.move" -> (open_dialog state Workspaces, Continue)
  | "opencode.highlights" ->
      (open_panel { state with screen_scroll = 0 } Highlights, Continue)
  | "opencode.update" ->
      let active =
        max 0
          (List.length
             (Tui_screens.update_buttons state.screens.update_state)
           - 1)
      in
      (open_panel { state with update_active = active } Update, Continue)
  | "server.pair" -> (open_panel state Pair, Continue)
  | "help.show" -> (open_panel state Help, Continue)
  | "opencode.status" -> (open_panel state Status, Continue)
  | "opencode.debug" -> (open_panel state Debug, Continue)
  | "usage.show" -> (open_usage state, Continue)
  | "messages.copy" ->
      (* routes/session/index.tsx messages.copy: last assistant (or
         completed compaction summary) before the revert boundary,
         text parts joined with newline, trimmed *)
      let session = (tui state).Tui.session in
      let history = Session.history session in
      let boundary =
        match session.Session.revert with
        | None -> List.length history
        | Some revert ->
            let rec find index = function
              | [] -> List.length history
              | message :: rest ->
                  if Message.id message = revert.Session.messageID then index
                  else find (index + 1) rest
            in
            find 0 history
      in
      let rec last index = function
        | [] -> None
        | message :: rest ->
            if index >= boundary then None
            else
              match last (index + 1) rest with
              | Some _ as found -> found
              | None -> (
                  match message with
                  | Message.Assistant m ->
                      Some
                        (m.content
                        |> List.filter_map (function
                             | Message.Text t -> Some t.text
                             | _ -> None)
                        |> String.concat "\n" |> String.trim)
                  | Message.Compaction
                      { status = Message.Compaction_completed { summary; _ }; _ }
                    when String.trim summary <> "" ->
                      Some (String.trim summary)
                  | _ -> None)
      in
      (match last 0 history with
       | None ->
           ( show_toast state
               (Tui_screens.toast_make ~variant:Tui_screens.Toast_error
                  "No assistant messages found"),
             Continue )
       | Some "" ->
           ( show_toast state
               (Tui_screens.toast_make ~variant:Tui_screens.Toast_error
                  "No text content found in last assistant message"),
             Continue )
       | Some text ->
           ( show_toast state
               (Tui_screens.toast_make ~variant:Tui_screens.Toast_success
                  "Message copied to clipboard!"),
             Copy_selection text ))
  | "session.copy.id" ->
      ( show_toast state
          (Tui_screens.toast_make ~variant:Tui_screens.Toast_success
             "Session ID copied to clipboard!"),
        Copy_selection (Session.id (tui state).Tui.session) )
  | "session.copy" ->
      (* routes/session session.copy: export transcript formatted
         with thinking=true, tools=true (formatSessionTranscript) *)
      let session = (tui state).Tui.session in
      let text =
        Session_cmd.format_session_transcript ~thinking:true ~tools:true
          session (Session.history session)
      in
      ( show_toast state
          (Tui_screens.toast_make ~variant:Tui_screens.Toast_success
             "Session transcript copied to clipboard!"),
        Copy_selection text )
  | "session.export" -> (open_export state, Continue)
  | "session.rename" ->
      let state =
        {
          state with
          rename_target = None;
          rename_text =
            Option.value (tui state).Tui.session.title ~default:"";
          rename_cursor =
            String.length
              (Option.value (tui state).Tui.session.title ~default:"");
        }
      in
      (open_panel state Rename, Continue)
  | "theme.mode" -> toggle_theme_mode state
  | "session.sidebar.toggle" ->
      if state.screens.plugin_panel <> None then
        ( {
            state with
            screens = { state.screens with plugin_panel = None };
            plugin_panel_focused = false;
          },
          Plugin_panel_close )
      else
        ( update_sidebar state (fun sidebar ->
              { sidebar with visible = not sidebar.visible }),
          Continue )
  | "pane.focus.left" ->
      ({ state with plugin_panel_focused = false }, Continue)
  | "pane.focus.right" ->
      ( {
          state with
          plugin_panel_focused = state.screens.plugin_panel <> None;
        },
        Continue )
  | "session.child.first" -> open_subagents_composer state
  | "session.parent" -> (
      match (tui state).Tui.session.Session.parentID with
      | Some parent -> (state, Activate_session parent)
      | None -> (state, Continue))
  | "composer.toggle" ->
      ( { state with
          composer =
            { state.composer with open_ = not state.composer.open_ };
        },
        Continue )
  | "agent.cycle" -> cycle_agent state
  | "agent.cycle.reverse" -> cycle_agent_dir state (-1)
  | "prompt.editor" ->
      (state, Open_editor (Tui_input.expanded_text state.input))
  | "app.toggle.diffwrap" ->
      (* app.tsx app.toggle.diffwrap: flip config diffs.wrap
         word<->none, persist, clear dialog *)
      let next =
        if diff_wrap_setting state = "word" then "none" else "word"
      in
      let previous = state.settings_stored in
      let settings_stored candidate =
        if Tui_dialogs.setting_id candidate = "diffs.wrap" then
          Some (Tui_dialogs.SString next)
        else previous candidate
      in
      ( close_dialog { state with settings_stored },
        Setting_changed ("diffs.wrap", Tui_dialogs.SString next) )
  | "session.toggle.scrollbar" ->
      (* session.toggle.scrollbar: flip config session.scrollbar
         (default false), persist via Setting_changed, clear the
         dialog (routes/session command run) *)
      let next = not state.screens.session_scrollbar in
      ( close_dialog
          {
            state with
            screens =
              { state.screens with session_scrollbar = next };
          },
        Setting_changed ("session.scrollbar", Tui_dialogs.SBool next) )
  | "session.toggle.thinking" ->
      (* session.toggle.thinking (routes/session command, keybind
         none by default): flip config session.thinking show/hide
         (default hide), persist via Setting_changed, clear the
         dialog *)
      let next = not state.screens.session_thinking_show in
      let app = state.live.app in
      let tui = { app.tui with Tui.thinking_show = next } in
      ( close_dialog
          {
            state with
            screens =
              { state.screens with session_thinking_show = next };
            live = { state.live with app = { app with tui } };
          },
        Setting_changed
          ( "session.thinking",
            Tui_dialogs.SString (if next then "show" else "hide") ) )
  | "session.toggle.exploration_grouping" ->
      (* session.toggle.exploration_grouping (routes/session
         command): flip config session.grouping auto/none *)
      let next = not state.screens.session_grouping_auto in
      let app = state.live.app in
      let tui = { app.tui with Tui.session_grouping_auto = next } in
      ( close_dialog
          {
            state with
            screens =
              { state.screens with session_grouping_auto = next };
            live = { state.live with app = { app with tui } };
          },
        Setting_changed
          ( "session.grouping",
            Tui_dialogs.SString (if next then "auto" else "none") ) )
  | "session.verbosity.cycle" ->
      (* session.verbosity.cycle: low -> medium -> high *)
      let next =
        match state.screens.session_verbosity with
        | "low" -> "medium"
        | "medium" -> "high"
        | _ -> "low"
      in
      let app = state.live.app in
      let tui = { app.tui with Tui.session_verbosity = next } in
      ( close_dialog
          {
            state with
            screens = { state.screens with session_verbosity = next };
            live = { state.live with app = { app with tui } };
          },
        Setting_changed
          ("session.verbosity", Tui_dialogs.SString next) )
  | "session.page.up" ->
      let _, view, _, _ = transcript_metrics state in
      (move_transcript state (-(max 1 (view / 2))), Continue)
  | "session.page.down" ->
      let _, view, _, _ = transcript_metrics state in
      (move_transcript state (max 1 (view / 2)), Continue)
  | "session.half.page.up" ->
      let _, view, _, _ = transcript_metrics state in
      (move_transcript state (-(max 1 (view / 4))), Continue)
  | "session.half.page.down" ->
      let _, view, _, _ = transcript_metrics state in
      (move_transcript state (max 1 (view / 4)), Continue)
  | "session.line.up" -> (move_transcript state (-1), Continue)
  | "session.line.down" -> (move_transcript state 1, Continue)
  | "session.first" -> (transcript_first state, Continue)
  | "session.last" -> (transcript_last state, Continue)
  | _ ->
      (* external TUI plugin keymap command (palette/bind): the
         caller dispatches into the plugin host *)
      if
        String.length command > 15
        && String.sub command 0 15 = "plugin.command:"
      then (state, Command command)
      else if
        List.exists
          (fun (o : Tui_input.completion_option) ->
            o.command_id = Some command)
          state.candidates.commands
        || List.exists
             (fun (c : Tui_dialog.command) -> c.id = command)
             state.commands
      then (state, Command ("plugin.command:" ^ command))
      else (state, Command command)

and dispatch_slash state name =
  (* Tui_slash registry: name/alias -> command id, 1:1. Unknown
     names pass through as server (custom) commands. *)
  match Tui_slash.resolve name with
  | Some command -> dispatch_command state command.Tui_slash.id
  | None ->
      if
        List.exists
          (fun (o : Tui_input.completion_option) ->
            o.command_id = Some name)
          state.candidates.commands
      then (state, Command ("plugin.command:" ^ name))
      else (state, Command name)


(* Settings change(direction): cycle/step the focused setting in
   place, selection and filter preserved (dialog-config.tsx
   preserveSelection); the caller persists via Setting_changed.
   Local stored view updates immediately so the footer re-renders
   with the new value before the save settles. *)
let change_setting state dialog direction =
  match Tui_dialog.selected_option dialog with
  | None -> (state, Continue)
  | Some item -> (
      match int_of_string_opt item.Tui_dialog.value with
      | Some index
        when index >= 0 && index < List.length Tui_dialogs.settings ->
          let setting = List.nth Tui_dialogs.settings index in
          if
            setting.Tui_dialogs.opens_picker && direction = 0
            && new_designs state
          then
            (* dialog-config.tsx: picker only in new designs;
               legacy enter cycles. Picker close returns to
               Settings current=theme.name. *)
            ( open_dialog
                {
                  state with
                  themes_return_settings = true;
                  settings_current = Some "theme.name";
                }
                Themes,
              Setting_open_picker (Tui_dialogs.setting_id setting) )
          else
            let theme_names =
              if Tui_dialogs.setting_id setting = "theme.name" then
                Some (Tui_themes.theme_list state.themes)
              else None
            in
            (match
               Tui_dialogs.setting_change ?theme_names
                 (state.settings_stored setting) setting
                 (if direction = 0 then 1 else direction)
             with
             | None -> (state, Continue)
             | Some next ->
                 let previous = state.settings_stored in
                 let settings_stored candidate =
                   if
                     Tui_dialogs.setting_id candidate
                     = Tui_dialogs.setting_id setting
                   then Some next
                   else previous candidate
                 in
                 let state = { state with settings_stored } in
                 let state =
                   match (Tui_dialogs.setting_id setting, next) with
                   | "session.tps", Tui_dialogs.SBool value ->
                       let app = state.live.app in
                       let tui = { app.tui with Tui.tps_show = value } in
                       {
                         state with
                         screens =
                           { state.screens with session_tps = value };
                         live =
                           { state.live with app = { app with tui } };
                       }
                   | "session.thinking", Tui_dialogs.SString value ->
                       let show = value = "show" in
                       let app = state.live.app in
                       let tui =
                         { app.tui with Tui.thinking_show = show }
                       in
                       {
                         state with
                         screens =
                           {
                             state.screens with
                             session_thinking_show = show;
                           };
                         live =
                           { state.live with app = { app with tui } };
                       }
                   | "session.grouping", Tui_dialogs.SString value ->
                       let auto = value <> "none" in
                       let app = state.live.app in
                       let tui =
                         { app.tui with Tui.session_grouping_auto = auto }
                       in
                       {
                         state with
                         screens =
                           {
                             state.screens with
                             session_grouping_auto = auto;
                           };
                         live =
                           { state.live with app = { app with tui } };
                       }
                   | "session.verbosity", Tui_dialogs.SString value ->
                       let app = state.live.app in
                       let tui = { app.tui with Tui.session_verbosity = value } in
                       {
                         state with
                         screens =
                           {
                             state.screens with
                             session_verbosity = value;
                           };
                         live =
                           { state.live with app = { app with tui } };
                       }
                   | "session.markdown", Tui_dialogs.SString value ->
                       let source = value = "source" in
                       let app = state.live.app in
                       let tui =
                         { app.tui with Tui.session_markdown_source = source }
                       in
                       {
                         state with
                         screens =
                           {
                             state.screens with
                             session_markdown_source = source;
                           };
                         live =
                           { state.live with app = { app with tui } };
                       }
                   | "tabs.scope", Tui_dialogs.SString scope ->
                       let directory = (tui state).Tui.directory in
                       let stored =
                         Tui_sidebar.load_stored_tabs ~scope ~directory ()
                       in
                       let session = (tui state).Tui.session in
                       let session_id = Session.id session in
                       let tabs =
                         if
                           List.exists
                             (fun (tab : Tui_sidebar.tab) ->
                               tab.session_id = session_id)
                             stored
                         then stored
                         else
                           stored
                           @ [
                               Tui_sidebar.make_tab
                                 ?title:session.Session.title session_id;
                             ]
                       in
                       {
                         state with
                         tabs =
                           {
                             state.tabs with
                             Tui_sidebar.tabs;
                             active = session_id;
                           };
                       }
                   | _ -> state
                 in
                 let tui = tui state in
                 let fresh =
                   Tui_dialogs.config_dialog ~theme:tui.Tui.theme
                     ~color_enabled:tui.Tui.color_enabled
                     ~new_designs:(new_designs state)
                     ~selected_id:(Tui_dialogs.setting_id setting)
                     ~stored:settings_stored ()
                 in
                 let dialog =
                   {
                     fresh with
                     Tui_dialog.filter = dialog.Tui_dialog.filter;
                     selected = dialog.Tui_dialog.selected;
                   }
                 in
                 ( { state with dialog = Some (Settings, dialog) },
                   Setting_changed (Tui_dialogs.setting_id setting, next) ))
      | _ -> (state, Continue))

(* --- connect subviews (dialog-integration.tsx) --- *)

let connect_integration state id =
  List.find_opt (fun item -> item.Connect.id = id) state.integrations

let close_connect state = { state with connect_view = None }

let set_connect_view state view = { state with connect_view = view }

(* Executor feeds: OAuth attempt arrived (auto/code/paste),
   command output, key/code error. *)
let set_connect_attempt state attempt =
  match state.connect_view with
  | Some (Connect_oauth { integration_id; title; _ }) ->
      let prompt =
        {
          cp_integration = integration_id;
          cp_title = title;
          cp_error = None;
          cp_text = "";
          cp_cursor = 0;
        }
      in
      if attempt.Connect.mode = `Code then
        set_connect_view state (Some (Connect_oauth_code (prompt, attempt)))
      else if attempt.paste then
        set_connect_view state
          (Some (Connect_oauth_paste (prompt, attempt)))
      else
        set_connect_view state
          (Some
             (Connect_oauth
                {
                  integration_id;
                  title;
                  attempt = Some attempt;
                  message = Connect.waiting_authorization;
                }))
  | _ -> state

let set_connect_command_output state ~output ~message =
  match state.connect_view with
  | Some (Connect_command view) ->
      set_connect_view state
        (Some (Connect_command { view with output; message }))
  | _ -> state

(* External form field: the executor reports whether opening the
   link succeeded; "I finished" stays disabled until it has
   (externalAnswer opened ||= result). *)
let set_connect_external_opened state opened =
  match state.connect_view with
  | Some (Connect_form form) ->
      set_connect_view state
        (Some
           (Connect_form
              { form with cf_opened = form.cf_opened || opened; cf_opening = false }))
  | _ -> state

let set_connect_error state error =
  match state.connect_view with
  | Some (Connect_key prompt) ->
      set_connect_view state
        (Some (Connect_key { prompt with cp_error = Some error }))
  | Some (Connect_oauth_code (prompt, attempt)) ->
      set_connect_view state
        (Some
           (Connect_oauth_code
              ({ prompt with cp_error = Some error }, attempt)))
  | Some (Connect_oauth_paste (prompt, attempt)) ->
      set_connect_view state
        (Some
           (Connect_oauth_paste
              ({ prompt with cp_error = Some error }, attempt)))
  | _ -> state

(* A form field starts from its default (formInitialValues /
   formSelected / multiselect default / text initial). *)
let connect_form_current_of form =
  Connect.form_plan form.cf_fields form.cf_answers
  |> List.find_map (function
       | `Ask field when not (List.mem field.Auth_login.key form.cf_done) ->
           Some field
       | _ -> None)

let connect_form_init form =
  let current = connect_form_current_of form in
  match current with
  | None -> form
  | Some field ->
      let text =
        if field.field_type = "string" && field.options <> [] && field.custom
        then Connect.form_custom_initial field
        else Connect.form_text_initial field
      in
      {
        form with
        cf_selected = Connect.form_selected_initial field;
        cf_editing = false;
        cf_text = text;
        cf_cursor = String.length text;
        cf_error = None;
        cf_opened = false;
        cf_opening = false;
        cf_multi = Connect.form_multi_initial field;
        cf_filter = "";
      }

let rec open_connect_method state (choice : Connect.choice) =
  let integration = choice.integration in
  let method_ = choice.method_ in
  let form =
    match method_ with
    | Auth_login.Key_method { form; _ }
    | Auth_login.OAuth_method { form; _ }
    | Auth_login.External_method { form; _ } ->
        form
    | _ -> None
  in
  match form with
  | Some fields
    when fields <> []
         && not
              (List.exists
                 (function `Ask _ -> true | `Default _ -> false)
                 (Connect.form_plan fields [])) ->
      (* Hidden-only form (the OpenCode account server field):
         the original submits the defaults immediately instead
         of showing a form. Parking in Connect_form rendered
         "Connecting..." and only finished on the next keypress,
         so the login panel appeared seconds late (or never
         until input). Open the method view now and hand the
         executor the default answers, exactly as
         connect_form_finish does after the last field. *)
      let answers =
        Connect.form_plan fields []
        |> List.filter_map (function
             | `Default field ->
                 Option.map (fun value -> (field.Auth_login.key, value)) field.default
             | `Ask _ -> None)
      in
      let state, _action = open_connect_method_direct state choice in
      ( state,
        Connect_form_answer
          (integration.id, Connect.method_value method_, answers) )
  | Some fields when fields <> [] ->
      let title =
        match method_ with
        | Auth_login.Key_method _ ->
            Connect.key_title integration method_
        | _ -> Connect.method_title method_
      in
      ( set_connect_view state
          (Some
             (Connect_form
                (connect_form_init
                   {
                     cf_integration = integration.id;
                     cf_method = Connect.method_value method_;
                     cf_title = title;
                     cf_fields = fields;
                     cf_answers = [];
                     cf_done = [];
                     cf_selected = 0;
                     cf_editing = false;
                     cf_text = "";
                     cf_cursor = 0;
                     cf_error = None;
                     cf_opened = false;
        cf_opening = false;
                     cf_multi = [];
                     cf_filter = "";
                   }))),
        Continue )
  | _ -> open_connect_method_direct state choice

and open_connect_method_direct state (choice : Connect.choice) =
  let integration = choice.integration in
  let title = Connect.method_title choice.method_ in
  let view, message =
    match choice.method_ with
    | Auth_login.Key_method _ ->
        ( Connect_key
            {
              cp_integration = integration.id;
              cp_title = Connect.key_title integration choice.method_;
              cp_error = None;
              cp_text = "";
              cp_cursor = 0;
            },
          None )
    | Auth_login.Command_method _ ->
        ( Connect_command
            {
              integration_id = integration.id;
              title;
              output = "";
              message = Connect.starting_command;
            },
          Some (Connect.method_value choice.method_) )
    | Auth_login.External_method _ ->
        ( Connect_oauth
            {
              integration_id = integration.id;
              title;
              attempt = None;
              message = Connect.connecting_external;
            },
          Some (Connect.method_value choice.method_) )
    | _ ->
        ( Connect_oauth
            {
              integration_id = integration.id;
              title;
              attempt = None;
              message = Connect.starting_authorization;
            },
          Some (Connect.method_value choice.method_) )
  in
  let state = set_connect_view state (Some view) in
  match message with
  | Some method_value ->
      (state, Connect_method_selected (integration.id, method_value))
  | None -> (state, Continue)

let open_connect_accounts state integration =
  let members = Connect.members integration state.integrations in
  let choices = Connect.choices members in
  let tui = tui state in
  let dialog =
    Connect.accounts_dialog ~theme:tui.Tui.theme
      ~color_enabled:tui.Tui.color_enabled
      ~new_designs:(new_designs state) members choices
  in
  set_connect_view state
    (Some
       (Connect_accounts
          { integration_id = integration.id; dialog; deleting = None }))

let open_connect_methods ?choices state integration =
  let members = Connect.members integration state.integrations in
  let choices = Option.value choices ~default:(Connect.choices members) in
  match choices with
  | [ choice ] -> open_connect_method state choice
  | _ ->
      let tui = tui state in
      let dialog =
        Connect.method_dialog ~theme:tui.Tui.theme
          ~color_enabled:tui.Tui.color_enabled
          ~new_designs:(new_designs state) integration choices
      in
      ( set_connect_view state
          (Some
             (Connect_methods { integration_id = integration.id; dialog })),
        Continue )

(* DialogIntegration onSelect: credentials manage, else method. *)
let open_connect_integration state integration_id =
  match connect_integration state integration_id with
  | None -> (state, Connect_selected integration_id)
  | Some integration ->
      let members = Connect.members integration state.integrations in
      let credentials =
        List.concat_map Connect.credential_connections members
      in
      if credentials <> [] then
        (open_connect_accounts state integration, Continue)
      else open_connect_methods state integration

(* DialogIntegration autoConnect (MCP sign-in): credentials open
   account management, otherwise straight to method selection. *)
let open_connect_auto state integration_id =
  match connect_integration state integration_id with
  | None -> (state, Connect_selected integration_id)
  | Some _integration -> open_connect_integration state integration_id

let select_dialog state kind value =
  let prior_dialog = state.dialog in
  let state = close_dialog state in
  match kind with
  | Plugins_list -> (
      (* plugins.tsx onSelect: registered TUI plugin toggles in
         place, an errored entry opens the error detail *)
      match
        List.find_opt
          (fun (entry : Tui_feature.plugin_entry) -> entry.key = value)
          (plugin_entries state)
      with
      | Some entry when entry.runtime = `Tui && entry.id <> None ->
          let id = Option.get entry.id in
          let disabled =
            if List.mem id state.plugin_disabled then
              List.filter (fun x -> x <> id) state.plugin_disabled
            else id :: state.plugin_disabled
          in
          let state = { state with plugin_disabled = disabled } in
          ( (match prior_dialog with
             | Some (Plugins_list, dialog) ->
                 rebuild_plugins_dialog state dialog
             | _ -> open_plugins_dialog state),
            Command ("plugins.toggle:" ^ id) )
      | Some entry when entry.error <> None ->
          let index =
            let rec find i = function
              | [] -> 0
              | (e : Tui_feature.plugin_entry) :: _
                when e.key = entry.key -> i
              | _ :: rest -> find (i + 1) rest
            in
            find 0 (visible_plugin_entries state)
          in
          (open_plugin_detail state entry index, Continue)
      | _ -> (open_plugins_dialog state, Continue))
  | Plugin_dialog -> (state, Continue)
  | Queued_prompts -> (
      (* onSelect steer: the chosen prompt runs next *)
      match int_of_string_opt value with
      | None -> (state, Continue)
      | Some index -> (
          match List.nth_opt state.queued index with
          | None -> (state, Continue)
          | Some entry ->
              (* mutatePending("steer"): delivery change in the
                 inbox, promoted before the next model call *)
              !pending_update_hook entry.pending_session_id
                entry.pending_id `Steer;
              let queued =
                List.mapi
                  (fun i e ->
                    if i = index then
                      { e with pending_delivery = Steer }
                    else e)
                  state.queued
              in
              ({ state with queued }, Continue)))
  | Pending_steer -> (
      match state.pending_steer_target with
      | None -> (state, Continue)
      | Some pending_id -> (
          match
            List.find_opt
              (fun entry -> entry.pending_id = pending_id)
              state.queued
          with
          | None -> ({ state with pending_steer_target = None }, Continue)
          | Some entry ->
              let state = { state with pending_steer_target = None } in
              if value = "queue" then begin
                !pending_update_hook entry.pending_session_id
                  entry.pending_id `Queue;
                ( {
                    state with
                    queued =
                      List.map
                        (fun e ->
                          if e.pending_id = pending_id then
                            { e with pending_delivery = Queue }
                          else e)
                        state.queued;
                  },
                  Continue )
              end
              else if value = "cancel" then begin
                !pending_update_hook entry.pending_session_id
                  entry.pending_id `Cancel;
                ( {
                    state with
                    queued =
                      List.filter
                        (fun e -> e.pending_id <> pending_id)
                        state.queued;
                  },
                  Continue )
              end
              else (state, Continue)))
  | Palette ->
      if
        String.length value > 8 && String.sub value 0 8 = "session:"
      then
        (* command-palette.tsx session onSelect: navigate *)
        let id = String.sub value 8 (String.length value - 8) in
        let tabs, _ = Tui_sidebar.activate state.tabs id in
        ({ state with tabs }, Activate_session id)
      else dispatch_command state value
  | Models ->
      let provider, model =
        match String.index_opt value '/' with
        | Some index ->
            ( String.sub value 0 index,
              String.sub value (index + 1)
                (String.length value - index - 1) )
        | None -> ("", value)
      in
      let entry =
        List.find_opt
          (fun (e : Tui_dialog.model_entry) ->
            e.provider_id = provider && e.model_id = model)
          state.models
      in
      let variants =
        Option.value (List.assoc_opt value state.model_variants) ~default:[]
      in
      (* dialog-model.tsx select(): set the model, then cur =
         variant.current() (the saved per-model preference); cur in
         list clears, a non-empty list replaces with DialogVariant
         (Select variant: Default first, then named variants), an
         empty list clears. *)
      let variant =
        match
          Model_preference.resolve_variant (Model_preference.load ())
            { Model_preference.provider_id = provider; model_id = model }
        with
        | Some v when List.mem v variants -> Some v
        | _ -> None
      in
      let app = state.live.app in
      let tui =
        {
          app.tui with
          Tui.provider;
          model;
          variant;
          model_label =
            (match entry with
             | Some e -> e.name
             | None ->
                 if app.tui.Tui.provider = provider
                    && app.tui.Tui.model = model
                 then app.tui.Tui.model_label
                 else "");
          provider_label =
            (match entry with
             | Some e -> e.provider_name
             | None ->
                 if app.tui.Tui.provider = provider then
                   app.tui.Tui.provider_label
                 else "");
        }
      in
      let state =
        {
          state with
          variants;
          variant_current = variant;
          live = { state.live with app = { app with tui } };
        }
      in
      let state =
        if variant = None && variants <> [] then open_dialog state Variants
        else state
      in
      (state, Model_selected value)
  | Agents ->
      let app = state.live.app in
      let tui = { app.tui with Tui.agent = value } in
      ( sync_agent_color
          { state with live = { state.live with app = { app with tui } } },
        Agent_selected value )
  | Sessions ->
      let tabs, _ = Tui_sidebar.activate state.tabs value in
      ( { state with tabs; session_to_delete = None },
        Activate_session value )
  | Timeline ->
      (* onSelect: onMove preview, then replace with
         DialogMessage (dialog-timeline.tsx) *)
      let state = jump_to_message state value in
      (open_dialog { state with message_target = Some value }
         Message_actions, Continue)
  | Fork ->
      (* dialog-fork.tsx fork(): pending spinner, caller forks
         (before = selected message) and settles via
         fork_settled/fork_failed *)
      ( { state with fork_pending = true },
        Command
          (if value = "" then "session.fork"
           else "session.fork:" ^ value) )
  | Diff_base ->
      ( {
          state with
          screens = { state.screens with diff_base = Some value };
          diff_selected = None;
          diff_scroll = 0;
          diff_reviewed = [];
          diff_hunk = None;
        }
        |> fun state -> open_panel state Diff,
        Command ("diff.base:" ^ value) )
  | Diff_source ->
      if value = "base" then (open_dialog state Diff_base, Continue)
      else
        ( {
            state with
            screens = { state.screens with diff_source = value };
            diff_selected = None;
            diff_scroll = 0;
            diff_reviewed = [];
            diff_hunk = None;
          }
          |> fun state -> open_panel state Diff,
          Command ("diff.source:" ^ value) )
  | Message_actions -> (
      let target = Option.value state.message_target ~default:"" in
      match value with
      | "message.jump" ->
          (* Jump to: dialog clears, transcript already previewed
             by onMove; scroll again to be exact *)
          (jump_to_message state target, Continue)
      | "session.fork" ->
          (* DialogFork with messageID forks immediately *)
          ( { state with fork_pending = true },
            Command ("session.fork:" ^ target) )
      | "session.revert" ->
          (* caller stages the revert, then revert_settled
             appends the restored prompt *)
          (state, Command ("session.revert:" ^ target))
      | "message.copy" ->
          (state, Command ("message.copy:" ^ target))
      | _ -> (state, Command (value ^ ":" ^ target)))
  | Themes ->
      let state, action = set_theme state value in
      if state.themes_return_settings then
        ( open_dialog { state with themes_return_settings = false } Settings,
          action )
      else (state, action)
  | Connect -> open_connect_integration state value
  | Variants ->
      let variant = Tui_dialogs.variant_value value in
      (set_variant state variant, Variant_selected variant)
  | Mcps -> (
      (* Enter: sign-in flow, error details, or nothing; the
         dialog stays open except for sign-in (dialog-mcp select) *)
      match Tui_dialogs.mcp_select state.mcp_servers value with
      | Tui_dialogs.Mcp_sign_in integration ->
          (state, Mcp_sign_in integration)
      | Tui_dialogs.Mcp_detail server ->
          let title, error, context =
            Tui_effects.mcp_error_detail server
          in
          let tui = tui state in
          let panel =
            Tui_dialogs.make_panel ~theme:tui.Tui.theme
              ~color_enabled:tui.Tui.color_enabled ~title
              (String.split_on_char '\n' (error ^ "\n" ^ context))
          in
          ({ state with panel = Some (Mcp_detail, panel) }, Continue)
      | Tui_dialogs.Mcp_nothing ->
          (open_dialog state Mcps, Continue))
  | Skills -> (state, Skill_selected value)
  | Open -> (
      match Tui_screens.open_decode_target value with
      | Some target -> (state, Open_selected target)
      | None -> (state, Continue))
  | Workspaces -> (
      match Tui_screens.workspace_decode value with
      | Some selection -> (state, Workspace_selected selection)
      | None -> (state, Continue))
  | Experiments -> (
      (* Enter/left/right all toggle (dialog-experiments change) *)
      match
        List.find_opt
          (fun experiment ->
            experiment.Tui_screens.experiment_id = value)
          Tui_screens.experiments
      with
      | None -> (state, Continue)
      | Some experiment -> (
          match
            Tui_screens.experiment_change
              ~config:state.screens.experiments_config
              ~flag_enabled:state.screens.experiments_flag_enabled
              ~flag_source_env:state.screens.experiments_flag_source_env
              ~saving:state.experiments_saving experiment
          with
          | Tui_screens.Experiment_toggle (id, next) ->
              let config =
                (id, next)
                :: List.remove_assoc id state.screens.experiments_config
              in
              let state =
                {
                  state with
                  screens =
                    { state.screens with experiments_config = config };
                }
              in
              (reopen_dialog state Experiments, Experiment_changed (id, next))
          | Tui_screens.Experiment_env_locked message ->
              ( open_dialog
                  (show_toast state
                     (Tui_screens.toast_make
                        ~variant:Tui_screens.Toast_warning message))
                  Experiments,
                Continue )
          | Tui_screens.Experiment_saving ->
              (reopen_dialog state Experiments, Continue)))
  | Stash -> (state, Stash_selected value)
  | Usage_select ->
      if String.length value >= 3 && String.sub value 0 3 = "go:" then
        (* Go rows have no onSelect; the dialog stays *)
        (open_dialog state Usage_select, Continue)
      else
        let detail =
          match state.usage_model with
          | Some detail -> detail
          | None ->
              {
                Tui_dialogs.model_name = value;
                left = None;
                resets = None;
                short = false;
                reached = false;
                limits = [];
              }
        in
        ( open_panel { state with usage_model = Some detail } Usage_model,
          Continue )
  | Settings -> (
      (* Enter = change(1), or open the picker for theme.name;
         dialog stays open with selection preserved. state here
         already had the dialog closed by select_dialog, so
         rebuild it focused on the chosen setting first. *)
      match int_of_string_opt value with
      | Some index
        when index >= 0 && index < List.length Tui_dialogs.settings ->
          let _setting = List.nth Tui_dialogs.settings index in
          let state = open_dialog state Settings in
          (match state.dialog with
           | Some (_, dialog) ->
               let position =
                 let rec find i = function
                   | [] -> index
                   | item :: rest ->
                       if item.Tui_dialog.value = value then i
                       else find (i + 1) rest
                 in
                 find 0 (Tui_dialog.visible_options dialog)
               in
               let dialog =
                 { dialog with Tui_dialog.selected = position }
               in
               change_setting
                 { state with dialog = Some (Settings, dialog) }
                 dialog 0
           | None -> (state, Continue))
      | _ -> (state, Continue))

(* dialog-model.tsx openAfterSignIn: google-ai-plan preset selects
   gemini-4-hydrogen/high when available, else the model picker
   filtered to the integration just connected. *)
let open_after_sign_in state integration_id =
  let preset =
    if integration_id = "google-ai-plan" then
      List.find_opt
        (fun (model : Tui_dialog.model_entry) ->
          model.provider_id = integration_id
          && model.model_id = "gemini-4-hydrogen")
        state.models
    else None
  in
  match preset with
  | Some _ ->
      let state, _ =
        select_dialog
          { state with model_integration = Some integration_id }
          Models (integration_id ^ "/gemini-4-hydrogen")
      in
      let variants =
        Option.value
          (List.assoc_opt (integration_id ^ "/gemini-4-hydrogen")
             state.model_variants)
          ~default:[]
      in
      (* select_dialog may chain into the variant picker; the
         preset already chose the variant, so close it. *)
      let state =
        if List.mem "high" variants then set_variant state (Some "high")
        else state
      in
      { state with dialog = None }
  | None ->
      open_dialog
        {
          state with
          model_integration = Some integration_id;
          model_discover_until = Some (Unix.gettimeofday () +. 10.0);
        }
        Models

(* --- submit / turn passthrough --- *)

let submit_prompt_inner ?(files = []) ?(mentions = []) ?(admit = true) state text =
  (* /secret <NAME> [discarded...]: masked write-only entry; only
     the name token is read so a typed value is never echoed or
     stored. /secret remove <NAME> removes. *)
  let trimmed = String.trim text in
  let secret_tokens =
    if trimmed = "/secret" then Some []
    else if String.length trimmed > 8 && String.sub trimmed 0 8 = "/secret " then
      Some
        (String.sub trimmed 8 (String.length trimmed - 8)
        |> String.split_on_char ' '
        |> List.filter (fun t -> t <> ""))
    else None
  in
  match secret_tokens with
  | Some ("remove" :: name :: _) ->
      (state, Secret_remove name)
  | Some (name :: _) ->
      if Tool_hooks.Env_secret.valid_name name then
        ( open_panel
            { state with secret_name = name; rename_text = ""; rename_cursor = 0 }
            Secret,
          Continue )
      else
        ( set_toast state (Some ("Invalid secret name: " ^ name)), Continue )
  | Some [] ->
      ( set_toast state (Some "Usage: /secret <NAME>"), Continue )
  | None ->
  if (tui state).Tui.model = "" then
    (* prompt/index.tsx promptModelWarning: no model selection ->
       warning toast (3000ms); DialogIntegration opens only when
       no provider is connected (useConnected), and signing in
       there just closes (no model-picker return). The prompt is
       not submitted and no user message is added. *)
    let connected =
      List.exists
        (fun (item : Connect.integration) -> item.connections <> [])
        state.integrations
      || List.exists
           (fun (model : Tui_dialog.model_entry) ->
             model.provider_id <> "opencode")
           state.models
    in
    let state =
      show_toast state
        (Tui_screens.toast_make ~variant:Tui_screens.Toast_warning
           ~duration_ms:3000 "Connect an integration to send prompts")
    in
    if connected then (state, Continue)
    else (open_dialog state Connect, Connect_prompt_warning)
  else if is_running state then
    (* prompt/index.tsx submit() defaults to steer: admitted at
       once as a pending row, delivered before the agent's next
       model call even mid-work -- not a parallel turn, and not
       parked until the turn ends (that is leader+return queue) *)
    (admit_pending ~mentions state ~delivery:Steer ~text ~files, Continue)
  else begin
    commit_model_selection state;
    if admit then admit_user ~files state text;
    let app = state.live.app in
    let tui =
      { app.tui with placeholder_index = app.tui.placeholder_index + 1 }
    in
    let live =
      Tui_live.begin_turn
        { state.live with app = { app with tui } }
        text
    in
    (* submitting re-sticks the transcript to the bottom
       (routes/session toBottom on submit) *)
    ({ state with live; transcript_offset = None }, Submit text)
  end

(* typed slash command (autocomplete dismissed, pasted, or with
   arguments): dispatch, never send to the model as a prompt.
   Resolution order mirrors prompt/index.tsx submitInner:
   argument keymap commands (cd/rename/btw) run locally, then a
   name in the location command list goes to session.command
   (server hook), and anything else is an ordinary prompt. *)
let parse_slash_head trimmed =
  (* prompt/parse.ts parseSlashHead with /\s/: name up to the
     first whitespace, arguments verbatim after that one
     separator character *)
  if String.length trimmed > 1 && trimmed.[0] = '/' then
    let body = String.sub trimmed 1 (String.length trimmed - 1) in
    let rec find i =
      if i >= String.length body then None
      else if
        body.[i] = ' ' || body.[i] = '\t' || body.[i] = '\n'
        || body.[i] = '\r'
      then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i ->
        Some
          ( String.sub body 0 i,
            String.sub body (i + 1) (String.length body - i - 1) )
    | None -> Some (body, "")
  else None

let submit_prompt ?(files = []) ?(mentions = []) state text =
  let trimmed = String.trim text in
  match parse_slash_head trimmed with
  | Some (name, _) when name = "secret" ->
      submit_prompt_inner ~files state text
  | Some (name, raw_args) -> (
      let args = String.trim raw_args in
      match Tui_slash.resolve name with
      | Some command -> (
          match command.Tui_slash.id with
          | "session.rename" when args <> "" ->
              ( state,
                Rename_submit (Session.id (tui state).Tui.session, args) )
          | "session.cd" ->
              if args = "" then
                ( show_toast state
                    (Tui_screens.toast_make
                       ~variant:Tui_screens.Toast_error
                       "Directory is required"),
                  Continue )
              else (state, Command ("session.cd:" ^ args))
          | "session.aside" ->
              if is_home state then
                ( show_toast state
                    (Tui_screens.toast_make
                       ~variant:Tui_screens.Toast_warning
                       "Open a session first"),
                  Continue )
              else if args = "" then (open_btw_prompt state, Continue)
              else
                ( open_btw state ~question:args ~answer:"",
                  Command ("btw:" ^ args) )
          | id -> dispatch_command state id)
      | None -> (
          (* plugin keymap slash (arguments or not): typed form
             runs the keymap command, never the model *)
          match
            List.find_opt
              (fun (o : Tui_input.completion_option) ->
                o.command_id <> None
                && (o.value = name || List.mem name o.aliases))
              state.candidates.commands
          with
          | Some option ->
              ( state,
                Command
                  ( "plugin.command:"
                    ^ Option.value option.command_id ~default:name
                    ^ "\n" ^ raw_args ) )
          | None -> (
              (* server command (init/review/automation, config,
                 MCP prompt, plugin transform): execute through
                 the host hook; the admitted prompt text drives
                 the turn / steer / queue exactly like a typed
                 prompt. A config command named goal replaces
                 the goal plugin, so the hook is consulted
                 before the /goal transport path. *)
              match
                !server_command_hook
                  ~session_id:(Session.id (tui state).Tui.session)
                  ~name ~args:raw_args
              with
              | Some (Ok (Some expanded)) ->
                  submit_prompt_inner ~files state expanded
              | Some (Ok None) -> (state, Continue)
              | Some (Error message) ->
                  ( show_toast state
                      (Tui_screens.toast_make
                         ~title:"Failed to run command"
                         ~variant:Tui_screens.Toast_error message),
                    Continue )
              | None when name = "goal" ->
                  (* /goal drives a turn: submit through the
                     transport, which executes the goal command
                     and runs the kickoff synthetic. Dispatching
                     it as a bare Command only wrote the kickoff
                     into history and never started the turn, so
                     the next ordinary prompt answered
                     kickoff+prompt together. Busy: execute at
                     once via the goal hook (pause/clear land
                     immediately, kickoff/resume synthetic steers
                     into the running turn), never as a pending
                     user prompt. Idle: no /goal user message is
                     admitted (goal.ts synthetic notice row only),
                     and pause/clear/status drive no turn. *)
                  if is_running state then
                    match !goal_command_hook with
                    | Some hook -> (
                        match
                          hook
                            ~session_id:
                              (Session.id (tui state).Tui.session)
                            ~text:args ~files ~mentions ~delivery:`Steer
                        with
                        | Ok _ -> (state, Continue)
                        | Error message ->
                            ( show_toast state
                                (Tui_screens.toast_make
                                   ~title:"Failed to run command"
                                   ~variant:Tui_screens.Toast_error
                                   message),
                              Continue ))
                    | None -> submit_prompt_inner ~files state text
                  else begin
                    stash_goal_submit
                      ~session_id:(Session.id (tui state).Tui.session)
                      ~files ~mentions ~delivery:`Steer;
                    submit_prompt_inner ~files ~admit:false state text
                  end
              | None -> submit_prompt_inner ~files state text)))
  | None -> submit_prompt_inner ~files state text

let on_turn_event state event =
  { state with live = Tui_live.on_turn_event state.live event }

let request_permission state request =
  {
    state with
    live = Tui_live.request_permission state.live request;
    permission_owner = Some (Session.id (tui state).Tui.session);
  }

let tick ?now state =
  let now = Option.value now ~default:(Unix.gettimeofday ()) in
  let state =
    (* DialogShellOutput 1s poll (dialog-shell-output.tsx): while
       the panel is open, re-read the job tail; a vanished job
       shows the missing-output error, identity between polls *)
    match (state.panel, state.shell_job) with
    | Some (Shell_output, _), Some (job_id, last)
      when now -. last >= 1.0 ->
        let session_id = (tui state).Tui.session.Session.id in
        let view =
          match Background_jobs.find session_id job_id with
          | Some job -> shell_view_of_job job
          | None ->
              let previous =
                Option.value state.screens.shell_view
                  ~default:
                    {
                      Tui_screens.shell_command = "";
                      shell_status = Tui_screens.Shell_exited None;
                      shell_output = None;
                      shell_omitted = false;
                      shell_error = None;
                    }
              in
              {
                previous with
                Tui_screens.shell_error = Some Tui_screens.shell_missing;
              }
        in
        open_panel
          {
            state with
            screens = { state.screens with shell_view = Some view };
            shell_job = Some (job_id, now);
          }
          Shell_output
    | _ -> state
  in
  let state =
    (* Title generation lands on the session object beside the
       turn (session/title.ts); the tab is a snapshot, so fold
       the generated title in here and keep the current tab
       first (2.6.3 rail). Identity when nothing changed, so
       the idle loop still skips the frame. *)
    let session = (tui state).Tui.session in
    let tabs =
      if
        List.exists
          (fun (tab : Tui_sidebar.tab) ->
            tab.session_id = Session.id session
            && session.title <> None && tab.title <> session.title)
          state.tabs.Tui_sidebar.tabs
      then
        List.map
          (fun (tab : Tui_sidebar.tab) ->
            if
              tab.session_id = Session.id session
              && session.title <> None && tab.title <> session.title
            then { tab with title = session.title; draft = false }
            else tab)
          state.tabs.Tui_sidebar.tabs
      else state.tabs.Tui_sidebar.tabs
    in
    let tabs =
      Tui_sidebar.pin_active tabs state.tabs.Tui_sidebar.active
    in
    if tabs == state.tabs.Tui_sidebar.tabs then state
    else
      {
        state with
        tabs = { state.tabs with Tui_sidebar.tabs };
      }
  in
  let state =
    (* toast auto-dismiss (ui/toast.tsx: duration ?? 5000, timer
       dismiss; hover pauses via toast_pause). toast_expired was
       never consulted, so toasts stuck forever. *)
    if
      Tui_screens.toast_expired ~now_ms:(now *. 1000.0) state.toast_queue
    then
      let queue =
        Tui_screens.toast_dismiss ~now_ms:(now *. 1000.0) state.toast_queue
      in
      {
        state with
        toast_queue = queue;
        toast =
          Option.map
            (fun (t : Tui_screens.toast) -> t.message)
            queue.Tui_screens.current;
        toast_hovered = false;
      }
    else state
  in
  let state =
    (* copy glyph check flips back after its window *)
    match state.copy_icon_copied with
    | Some (_, expiry) when now >= expiry ->
        { state with copy_icon_copied = None }
    | _ -> state
  in
  let state =
    (* media transport: playing position advances with the
       clock, ends pause (or loop), the OSD flash expires after
       1200ms (viewer.tsx OSD_MS). Identity when idle. *)
    let dt =
      if state.media_tick_at <= 0. then 0.
      else max 0. (min 1. (now -. state.media_tick_at))
    in
    let advance playing position duration loop =
      if not playing || dt = 0. then (playing, position)
      else
        let next = position +. dt in
        if duration > 0. && next >= duration then
          if loop then (true, next -. duration) else (false, duration)
        else (true, next)
    in
    let media_playing, media_position =
      advance
        (state.media_viewer && state.media_playing)
        state.media_position state.media_duration state.media_loop
    in
    let media_playing =
      if state.media_viewer then media_playing else state.media_playing
    in
    let pip_playing, pip_position =
      advance
        (state.pip_item <> None && not state.media_viewer
        && state.pip_playing)
        state.pip_position state.pip_duration state.pip_loop
    in
    let pip_playing =
      if state.pip_item <> None && not state.media_viewer then pip_playing
      else state.pip_playing
    in
    let media_osd =
      match state.media_osd with
      | Some (_, expiry) when now >= expiry -> None
      | osd -> osd
    in
    if
      media_playing = state.media_playing
      && media_position = state.media_position
      && pip_playing = state.pip_playing
      && pip_position = state.pip_position
      && media_osd = state.media_osd
    then
      if state.media_tick_at = now then state
      else { state with media_tick_at = now }
    else
      {
        state with
        media_playing;
        media_position;
        pip_playing;
        pip_position;
        media_osd;
        media_tick_at = now;
      }
  in
  let state =
    (* timed leader expiry (registerTimedLeader timeoutMs) *)
    match leader_deadline state with
    | Some deadline when now >= deadline ->
        let app = state.live.app in
        {
          state with
          live =
            {
              state.live with
              app = { app with leader = Tui_dialog.Idle };
            };
        }
    | _ -> state
  in
  let state =
    (* marquee steps on its 80ms interval regardless of how
       often the loop ticks (debug-fps cadence, drive ticker).
       Idle tick is the physical identity so the wiring loop can
       skip the frame entirely (no 500ms full redraw at rest). *)
    let live = Tui_live.tick ~now state.live in
    if not (tab_marquee_active state) then
      if live == state.live && state.tab_marquee_offset = 0 then state
      else { state with live; tab_marquee_offset = 0 }
    else if now -. state.tab_marquee_at >= 0.08 then
      {
        state with
        live;
        tab_marquee_offset = state.tab_marquee_offset + 1;
        tab_marquee_at = now;
      }
    else if live == state.live then state
    else { state with live }
  in
  let state =
    (* drag-selection edge autoscroll: pointer held beyond the
       transcript edge scrolls one line per 50ms step and the
       selection end stays pinned to the edge row; the anchor
       shifts with the content. Identity when not due / at the
       scroll limit so idle frames still skip. *)
    match state.sel_autoscroll with
    | Some (dir, px, last) when state.text_selecting && now -. last >= 0.05 ->
        let _, view, _, offset = transcript_metrics state in
        let strip = if (layout state).tabs_horizontal then 1 else 0 in
        let next = set_transcript_offset state (offset + dir) in
        let _, _, _, offset' = transcript_metrics next in
        let moved = offset' - offset in
        if moved = 0 then
          { state with sel_autoscroll = Some (dir, px, now) }
        else
          let shift (x, y) = (x, y - moved) in
          let edge_y = if dir < 0 then strip else strip + view - 1 in
          let selection =
            match state.text_selection with
            | Some (anchor, _) -> Some (shift anchor, (px, edge_y))
            | None -> None
          in
          {
            next with
            text_selection = selection;
            sel_anchor_span =
              Option.map
                (fun (a, b) -> (shift a, shift b))
                state.sel_anchor_span;
            sel_autoscroll = Some (dir, px, now);
          }
    | _ -> state
  in
  let state =
  (* DiffBaseDialog debounce/resource phases *)
  match (state.dialog, state.diff_base_due) with
  | Some (Diff_base, dialog), Some (due, query, execute) when now >= due ->
      if not execute then
        (* debounced query lands: resource refetch starts *)
        let loading =
          {
            (diff_base_dialog state ~status:`Loading []) with
            Tui_dialog.filter = dialog.filter;
          }
        in
        {
          state with
          dialog = Some (Diff_base, loading);
          diff_base_status = `Loading;
          diff_base_due = Some (now +. 0.01, query, true);
        }
      else
        let status, names =
          match state.screens.diff_branch_search query with
          | Ok names -> (`Idle, names)
          | Error _ -> (`Error, [])
        in
        let dialog =
          {
            (diff_base_dialog state ~status names) with
            Tui_dialog.filter = dialog.filter;
            selected =
              (match
                 List.fold_left
                 (fun acc (index, name) ->
                   match acc with
                   | Some _ -> acc
                   | None ->
                       if diff_base_current state name then Some index
                       else None)
                 None
                 (List.mapi (fun index name -> (index, name)) names)
               with
               | Some index -> index
               | None -> 0);
          }
        in
        {
          state with
          dialog = Some (Diff_base, dialog);
          diff_base_status = status;
          diff_base_due = None;
        }
  | _ -> state
  in
  let state =
    (* dialog-session-list.tsx 150ms search debounce settles *)
    match (state.dialog, state.session_search_due) with
    | Some (Sessions, _), Some due when now >= due ->
        rebuild_sessions_dialog { state with session_search_due = None }
    | _, Some due when now >= due -> { state with session_search_due = None }
    | _ -> state
  in
  (* dialog-model.tsx discovering window: after 10s a
     provider-less integration lists every model *)
  match (state.dialog, state.model_discover_until) with
  | Some (Models, dialog), Some due when now >= due ->
      let state = { state with model_discover_until = None } in
      let has_models =
        match state.model_integration with
        | None -> true
        | Some integration ->
            List.exists
              (fun (model : Tui_dialog.model_entry) ->
                model.provider_id = integration
                || (integration = "opencode"
                   && model.provider_id = "opencode-go"))
              state.models
      in
      if has_models then state
      else
        let state =
          open_dialog { state with model_integration = None } Models
        in
        (match state.dialog with
         | Some (Models, rebuilt) ->
             {
               state with
               dialog =
                 Some (Models, { rebuilt with Tui_dialog.filter = dialog.filter });
             }
         | _ -> state)
  | _, Some due when now >= due -> { state with model_discover_until = None }
  | _ -> state

(* Seconds until the next diff-base phase, for the idle loop *)
let diff_base_timeout state =
  let dues =
    List.filter_map
      (fun due -> due)
      [
        Option.map (fun (due, _, _) -> due) state.diff_base_due;
        state.session_search_due;
        state.model_discover_until;
      ]
  in
  match dues with
  | [] -> None
  | _ ->
      Some
        (max 0.01
           (List.fold_left min max_float dues -. Unix.gettimeofday ()))

(* After a turn settles, pending prompts for the current session
   deliver in inbox-plan order: steers first (one that no step
   boundary promoted -- the turn ended first), then one queued
   prompt; the rest stay parked for the next settle. A prompt
   typed for another session stays held until that session is
   current again. Entries already promoted into history drop. *)
(* [session] is the drain target: promoted-into-history must be
   judged against that session, not whichever tab is current --
   after a tab switch the current history lacks the promoted
   steer, so the entry survived and re-drove the same prompt. *)
let next_pending ?session state session_id =
  let in_history entry =
    match session with
    | Some session -> pending_in_session session entry
    | None -> pending_in_history state entry
  in
  let queued =
    List.filter
      (fun entry ->
        entry.pending_session_id <> session_id
        || not (in_history entry))
      state.queued
  in
  let mine =
    List.filter
      (fun entry -> entry.pending_session_id = session_id)
      queued
  in
  let next =
    match
      List.find_opt
        (fun entry -> entry.pending_delivery = Steer)
        mine
    with
    | Some _ as entry -> entry
    | None -> (
        match mine with entry :: _ -> Some entry | [] -> None)
  in
  match next with
  | None -> ({ state with queued }, None)
  | Some entry ->
      ( { state with
          queued =
            List.filter
              (fun e -> e.pending_id <> entry.pending_id)
              queued;
        },
        Some entry )

let dequeue state =
  let session_id = Session.id (tui state).Tui.session in
  match next_pending state session_id with
  | state, Some entry ->
      if is_goal_command_text entry.pending_text then
        stash_goal_submit ~session_id ~files:entry.pending_files
          ~mentions:entry.pending_mentions ~delivery:
            (match entry.pending_delivery with
             | Steer -> `Steer
             | Queue -> `Queue)
      else
        admit_user ~id:entry.pending_id ~files:entry.pending_files
          ~time_created:entry.pending_admitted_at state
          entry.pending_text;
      let live = Tui_live.begin_turn state.live entry.pending_text in
      ({ state with live }, Submit entry.pending_text)
  | state, None -> (state, Continue)

let finish_turn state =
  let live, _error = Tui_live.finish_turn state.live in
  dequeue { state with live }

let fail_turn state message =
  let live, _ = Tui_live.fail_turn state.live message in
  dequeue { state with live }

let interrupt_turn state =
  dequeue { state with live = Tui_live.interrupt_turn state.live }

(* Concurrent drives (the original's per-session executions):
   switching tabs mid-turn applies at once, submitting on another
   session starts its turn on its own thread while this one keeps
   running, and each session's live fold stashes/restores on
   switch. All drives share one state ref; [drive_mutex]
   serializes state read-modify-writes (poll steps, stream render
   merges, queue drains) while transports run outside it.
   Permission/question asks serialize globally and pause the
   poller, as the surface presents one pending ask at a time.
   Actions that move the surface (activate, submit elsewhere)
   apply immediately; other actions (commands, fork, exit, ...)
   defer until this turn settles, then apply in order through
   [on_pending_action]. The queue drains after every settle --
   error and interrupt included -- for the drive's own session. *)
let drive_mutex = Mutex.create ()
let drive_lock_owner = ref (-1)
let drive_lock_depth = ref 0

(* Reentrant for nested state read-modify-writes on one thread.
   Render must NOT take this lock: draw() holds draw_mutex while
   rendering, and the drive ticker holds this lock while taking
   draw_mutex -- if render (tab status) also took this lock the
   two threads deadlock AB-BA (permanent TUI freeze, seen around
   catalog-refresh/model-switch redraws). The drive registry
   therefore has its own leaf mutex below. *)
let with_state_lock f =
  let me = Thread.id (Thread.self ()) in
  if !drive_lock_owner = me then (
    incr drive_lock_depth;
    Fun.protect
      ~finally:(fun () -> decr drive_lock_depth)
      f)
  else (
    Mutex.lock drive_mutex;
    drive_lock_owner := me;
    drive_lock_depth := 1;
    Fun.protect
      ~finally:(fun () ->
        drive_lock_owner := -1;
        drive_lock_depth := 0;
        Mutex.unlock drive_mutex)
      f)

(* session id -> (owner thread, interrupt flag, claim depth).
   Leaf lock: registry helpers never call out, so any lock order
   (state -> registry, draw -> registry) is safe. *)
let drive_registry : (string, int * bool ref * int ref) Hashtbl.t =
  Hashtbl.create 8

let drive_registry_mutex = Mutex.create ()

let with_registry_lock f =
  Mutex.lock drive_registry_mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock drive_registry_mutex) f

let drive_claim session_id =
  with_registry_lock (fun () ->
      let me = Thread.id (Thread.self ()) in
      match Hashtbl.find_opt drive_registry session_id with
      | None ->
          let flag = ref false in
          Hashtbl.replace drive_registry session_id (me, flag, ref 1);
          Some flag
      | Some (owner, flag, depth) when owner = me ->
          incr depth;
          Some flag
      | Some _ -> None)

let drive_release session_id =
  with_registry_lock (fun () ->
      match Hashtbl.find_opt drive_registry session_id with
      | Some (owner, _, depth) when owner = Thread.id (Thread.self ()) ->
          decr depth;
          if !depth <= 0 then Hashtbl.remove drive_registry session_id
      | _ -> ())

let drive_interrupt session_id =
  with_registry_lock (fun () ->
      match Hashtbl.find_opt drive_registry session_id with
      | Some (_, flag, _) -> flag := true
      | None -> ())

let drive_running session_id =
  with_registry_lock (fun () -> Hashtbl.mem drive_registry session_id)

(* One pending ask owns the terminal at a time. *)
let ask_mutex = Mutex.create ()
let ask_active = ref 0

let begin_terminal_ask () =
  Mutex.lock ask_mutex;
  incr ask_active;
  Mutex.unlock ask_mutex

let end_terminal_ask () =
  Mutex.lock ask_mutex;
  decr ask_active;
  Mutex.unlock ask_mutex

let terminal_ask_active () =
  Mutex.lock ask_mutex;
  let active = !ask_active > 0 in
  Mutex.unlock ask_mutex;
  active

(* A submit that cannot start a drive now (its session already
   has one, or an ask owns the terminal): park it as a steer
   entry keyed by the already-admitted user message, so the
   owning drive drains it without duplicating the message. *)
let queue_submitted state text =
  let session = (tui state).Tui.session in
  let id, admitted_at =
    match
      Session.history session |> List.rev
      |> List.find_opt (fun message ->
             Message.type_name message = "user"
             && Message.text_of message = text)
    with
    | Some message -> (Message.id message, Message.time_created message)
    | None -> (Message.create_id (), Message.now_ms ())
  in
  let entry =
    {
      pending_session_id = Session.id session;
      pending_id = id;
      pending_text = text;
      pending_files = [];
      pending_mentions = [];
      pending_delivery = Steer;
      pending_admitted_at = admitted_at;
    }
  in
  if
    List.exists
      (fun e -> e.pending_id = entry.pending_id)
      state.queued
  then state
  else begin
    !pending_admit_hook entry;
    { state with queued = state.queued @ [ entry ] }
  end

let rec drive_impl ~shared_state ?(on_render = fun _ -> ()) ?ask
    ?poll_interrupt ?poll_event ?on_pending_action ?on_settle ~transport
    ~session
    ~live prompt =
  let state = shared_state in
  let pending : action list ref = ref [] in
  let apply_pending () =
    let actions = !pending in
    pending := [];
    with_state_lock (fun () ->
        List.iter
          (fun action ->
            state :=
              match on_pending_action with
              | Some apply -> apply action !state
              | None -> !state)
          actions;
        (* prompts queued for a fork carry the placeholder
           target; they belong to whatever session the pending
           actions landed on *)
        let current = Session.id (tui !state).Tui.session in
        state :=
          {
            !state with
            queued =
              List.map
                (fun entry ->
                  if entry.pending_session_id = "" then
                    { entry with pending_session_id = current }
                  else entry)
                !state.queued;
          })
  in
  let rec run ~session:drive_session ~live:live0 prompt =
    let session_id = Session.id drive_session in
    match drive_claim session_id with
    | None ->
        (* another drive owns this session; the prompt is in
           history/inbox and that drain picks it up *)
        Ok ()
    | Some interrupt_flag ->
        Fun.protect
          ~finally:(fun () -> drive_release session_id)
          (fun () ->
            interrupt_flag := false;
            let spawn_concurrent text =
              (* state is current on the target session, its live
                 already begin_turn'd by submit; capture both
                 before the user can switch away. Caller holds
                 [drive_mutex]. *)
              let session = (tui !state).Tui.session in
              let live = !state.live in
              if drive_running (Session.id session) then
                state := queue_submitted !state text
              else
                ignore
                  (Thread.create
                     (fun () ->
                       ignore
                         (drive_impl ~shared_state:state ~on_render ?ask
                            ?on_pending_action ?on_settle ~transport ~session
                            ~live
                            text))
                     ())
            in
            (* Terminal input must not wait for stream events:
               while the model thinks (no tokens), scrollbar
               drags / typing / esc still have to land, as in
               the original async loop. A poller thread steps
               [poll_event] on a cadence independent of the
               stream; [drive_mutex] serializes it against
               stream renders, and polling pauses while an ask
               owns the terminal. Background drives have no
               [poll_event]; esc reaches them through the
               registry interrupt flag. *)
            let poll_locked () =
              match poll_event with
              | None -> (
                  match poll_interrupt with
                  | Some poll -> poll !state.live
                  | None -> !interrupt_flag)
              | Some poll_event ->
                  if terminal_ask_active () then !interrupt_flag
                  else
                    let next, action = poll_event !state in
                    state := next;
                    let current_id =
                      Session.id (tui !state).Tui.session
                    in
                    (match action with
                     | Interrupt ->
                         drive_interrupt current_id;
                         if current_id = session_id then
                           interrupt_flag := true
                     | Submit text when current_id <> session_id ->
                         spawn_concurrent text
                     | Submit text -> state := queue_submitted !state text
                     | Activate_session _ | Shell_command _ -> (
                         (* busy !shell runs at once like the
                            original's async session.shell send;
                            deferring to settle put it after the
                            queued prompt and out of its context *)
                         match on_pending_action with
                         | Some apply -> state := apply action !state
                         | None -> ())
                     | Background ->
                         let backgrounded =
                           Background_jobs.background_all current_id
                         in
                         if backgrounded <> [] then
                           state :=
                             {
                               !state with
                               queued =
                                 !state.queued
                                 @ [
                                     {
                                       pending_session_id = current_id;
                                       pending_id =
                                         "msg_"
                                         ^ Message.Identifier.ascending ();
                                       pending_text =
                                         Background_jobs
                                         .background_synthetic_text
                                           backgrounded;
                                       pending_files = [];
                                       pending_mentions = [];
                                       pending_delivery = Steer;
                                       pending_admitted_at =
                                         Message.now_ms ();
                                     };
                                   ];
                             }
                     | Continue | Permission_reply _ -> ()
                     | _ -> pending := !pending @ [ action ]);
                    !interrupt_flag
            in
            let poll_interrupt _live =
              if !interrupt_flag then true
              else with_state_lock poll_locked
            in
            let ask =
              match ask with
              | None -> None
              | Some ask ->
                  Some
                    (fun request ->
                      begin_terminal_ask ();
                      Fun.protect ~finally:end_terminal_ask (fun () ->
                          ask request))
            in
            let poller_stop = ref false in
            let poller =
              match poll_event with
              | None -> None
              | Some _ ->
                  Some
                    (Thread.create
                       (fun () ->
                         while not !poller_stop do
                           Thread.delay 0.016;
                           if not !poller_stop then
                             ignore (poll_interrupt !state.live)
                         done)
                       ())
            in
            (* Merge a stream render into the shared state: only
               the current session's live is replaced; a
               background session's fold stashes for its tab. *)
            let merge_live live =
              with_state_lock (fun () ->
                  let current = tui !state in
                  let current_id = Session.id current.Tui.session in
                  let app = live.Tui_live.app in
                  let live =
                    if current_id = session_id then
                      {
                        live with
                        (* esc arm lives in the drive state
                           (poller); the stream copy never sees
                           it, so a render between the two esc
                           presses must not disarm *)
                        Tui_live.interrupt_armed_at =
                          (if live.Tui_live.phase = Tui_live.Running
                           then !state.live.Tui_live.interrupt_armed_at
                           else None);
                        Tui_live.app =
                          {
                            app with
                            leader = !state.live.app.leader;
                            pasting = !state.live.app.pasting;
                            mouse = !state.live.app.mouse;
                            width = !state.live.app.width;
                            height = !state.live.app.height;
                            tui =
                              {
                                app.tui with
                                Tui.agent = current.Tui.agent;
                                model = current.Tui.model;
                                provider = current.Tui.provider;
                                variant = current.Tui.variant;
                                model_label = current.Tui.model_label;
                                provider_label =
                                  current.Tui.provider_label;
                              };
                          };
                      }
                    else live
                  in
                  let live_by_session =
                    (session_id, live)
                    :: List.filter
                         (fun (id, _) -> id <> session_id)
                         !state.live_by_session
                  in
                  state :=
                    if current_id = session_id then
                      { !state with live; live_by_session }
                    else { !state with live_by_session };
                  !state)
            in
            Provider_transport.set_interrupt_check
              (Some (fun () -> !interrupt_flag));
            let live, result =
              Fun.protect
                ~finally:(fun () ->
                  Provider_transport.set_interrupt_check None;
                  poller_stop := true;
                  match poller with
                  | Some thread -> Thread.join thread
                  | None -> ())
                (fun () ->
                  Tui_live.drive
                    ~on_render:(fun live -> on_render (merge_live live))
                    ?ask ~poll_interrupt ?on_settle ~transport live0 prompt)
            in
            ignore (merge_live live);
            (* Drain this session's parked prompts (steer first,
               then one queue), admitting against the drive
               session even if another tab is current now. *)
            let next_entry target_id target_session =
              with_state_lock (fun () ->
                  match
                    next_pending ~session:target_session !state target_id
                  with
                  | next_state, Some entry ->
                      state := next_state;
                      let admit_state =
                        let app = !state.live.app in
                        {
                          !state with
                          live =
                            {
                              !state.live with
                              app =
                                {
                                  app with
                                  tui =
                                    {
                                      app.tui with
                                      Tui.session = target_session;
                                    };
                                };
                            };
                        }
                      in
                      if is_goal_command_text entry.pending_text then
                        stash_goal_submit ~session_id:target_id
                          ~files:entry.pending_files
                          ~mentions:entry.pending_mentions ~delivery:
                            (match entry.pending_delivery with
                             | Steer -> `Steer
                             | Queue -> `Queue)
                      else
                        admit_user ~id:entry.pending_id
                          ~files:entry.pending_files
                          ~time_created:entry.pending_admitted_at
                          admit_state entry.pending_text;
                      Some entry
                  | next_state, None ->
                      state := next_state;
                      None)
            in
            match next_entry session_id drive_session with
            | Some entry ->
                run ~session:drive_session
                  ~live:(Tui_live.begin_turn live entry.pending_text)
                  entry.pending_text
            | None ->
                if !pending <> [] then begin
                  apply_pending ();
                  (* a deferred switch/fork landed on a session
                     with parked prompts and no drive of its own:
                     drain one here *)
                  let current = (tui !state).Tui.session in
                  let current_id = Session.id current in
                  if current_id <> session_id
                     && not (drive_running current_id)
                  then
                    match next_entry current_id current with
                    | Some entry ->
                        run ~session:current
                          ~live:
                            (Tui_live.begin_turn !state.live
                               entry.pending_text)
                          entry.pending_text
                    | None -> result
                  else result
                end
                else result)
  in
  run ~session ~live prompt

let drive ?shared_state ?on_render ?ask ?poll_interrupt ?poll_event
    ?on_pending_action ?on_settle ~transport state prompt =
  let shared_state =
    match shared_state with Some ref_ -> ref_ | None -> ref state
  in
  let session, live =
    with_state_lock (fun () -> ((tui !shared_state).Tui.session, !shared_state.live))
  in
  let result =
    drive_impl ~shared_state ?on_render ?ask ?poll_interrupt ?poll_event
      ?on_pending_action ?on_settle ~transport ~session ~live prompt
  in
  (!shared_state, result)

(* --- notty event -> prompt key --- *)

let input_key_of_event (event : Notty.Unescape.event) : Tui_input.key =
  let ctrl letter = Tui_notty.is_ctrl letter event in
  (* config/keybind.ts input.* defaults. Shift/alt variants must be
     checked before the plain ctrl/alt letter: is_ctrl lowercases,
     so ctrl+shift+a would otherwise read as ctrl+a. *)
  let ascii =
    match event with
    | `Key (`ASCII c, mods) -> Some (Char.lowercase_ascii c, mods)
    | _ -> None
  in
  let has mods m = Tui_notty.has_mod mods m in
  match ascii with
  | Some ('a', mods) when has mods `Ctrl && has mods `Shift ->
      Tui_input.Select_line_home
  | Some ('e', mods) when has mods `Ctrl && has mods `Shift ->
      Tui_input.Select_line_end
  | Some ('d', mods) when has mods `Ctrl && has mods `Shift ->
      Tui_input.Delete_line
  | Some ('a', mods) when has mods `Meta && has mods `Shift ->
      Tui_input.Select_visual_line_home
  | Some ('e', mods) when has mods `Meta && has mods `Shift ->
      Tui_input.Select_visual_line_end
  | Some ('f', mods) when has mods `Meta && has mods `Shift ->
      Tui_input.Select_word_forward
  | Some ('b', mods) when has mods `Meta && has mods `Shift ->
      Tui_input.Select_word_backward
  | Some ('f', mods) when has mods `Meta -> Tui_input.Word_forward
  | Some ('b', mods) when has mods `Meta -> Tui_input.Word_backward
  | Some ('d', mods) when has mods `Meta -> Tui_input.Delete_word_forward
  | Some ('a', mods) when has mods `Meta -> Tui_input.Visual_line_home
  | Some ('e', mods) when has mods `Meta -> Tui_input.Visual_line_end
  | Some ('-', mods) when has mods `Ctrl -> Tui_input.Undo
  | Some ('.', mods) when has mods `Ctrl -> Tui_input.Redo
  | _ ->
      if Tui_notty.is_return event then Tui_input.Enter
      else if Tui_notty.is_newline event then Tui_input.Newline
      else if ctrl 'c' then Tui_input.Ctrl_c
      else if ctrl 'p' then Tui_input.Ctrl_p
      else if ctrl 'n' then Tui_input.Ctrl_n
      else if ctrl 'a' then Tui_input.Line_home
      else if ctrl 'e' then Tui_input.Line_end
      else if ctrl 'k' then Tui_input.Delete_to_line_end
      else if ctrl 'u' then Tui_input.Delete_to_line_start
      else if ctrl 'w' then Tui_input.Delete_word_backward
      else if ctrl 'b' then Tui_input.Left
      else if ctrl 'f' then Tui_input.Right
      (* input.delete ctrl+d; app.exit claims it first only on an
         empty normal-mode prompt (dispatch above) *)
      else if ctrl 'd' then Tui_input.Delete
      else
        match event with
        | `Key (`Escape, []) -> Tui_input.Escape
        | `Key (`Backspace, mods) ->
            if has mods `Meta || has mods `Ctrl then
              Tui_input.Delete_word_backward
            else Tui_input.Backspace
        | `Key (`Delete, mods) ->
            if has mods `Meta || has mods `Ctrl then
              Tui_input.Delete_word_forward
            else Tui_input.Delete
        | `Key (`Tab, _) -> Tui_input.Tab
        | `Key (`Home, mods) ->
            if has mods `Shift then Tui_input.Select_buffer_home
            else Tui_input.Line_home
        | `Key (`End, mods) ->
            if has mods `Shift then Tui_input.Select_buffer_end
            else Tui_input.Line_end
        | `Key (`Arrow `Left, mods) ->
            if has mods `Meta && has mods `Shift then
              Tui_input.Select_word_backward
            else if has mods `Meta || has mods `Ctrl then
              Tui_input.Word_backward
            else if has mods `Shift then Tui_input.Select_left
            else Tui_input.Left
        | `Key (`Arrow `Right, mods) ->
            if has mods `Meta && has mods `Shift then
              Tui_input.Select_word_forward
            else if has mods `Meta || has mods `Ctrl then
              Tui_input.Word_forward
            else if has mods `Shift then Tui_input.Select_right
            else Tui_input.Right
        | `Key (`Arrow `Up, mods) ->
            if has mods `Shift then Tui_input.Select_up else Tui_input.Up
        | `Key (`Arrow `Down, mods) ->
            if has mods `Shift then Tui_input.Select_down else Tui_input.Down
        | _ -> (
            match Tui_notty.text_of_event event with
            | Some text -> Tui_input.Char text
            | None -> Tui_input.Other)

let composer_key_of_event (event : Notty.Unescape.event) =
  if Tui_notty.is_return event then Tui_sidebar.Return
  else if Tui_notty.is_ctrl 'd' event then Tui_sidebar.Ctrl_d
  else if Tui_notty.is_ctrl 'c' event then Tui_sidebar.Composer_ctrl_c
  else
    match event with
    | `Key (`Escape, []) -> Tui_sidebar.Composer_escape
    | `Key (`Arrow `Left, _) -> Tui_sidebar.Left
    | `Key (`Arrow `Right, _) -> Tui_sidebar.Right
    | `Key (`Arrow `Up, _) -> Tui_sidebar.Up
    | `Key (`Arrow `Down, _) -> Tui_sidebar.Down
    | _ -> Tui_sidebar.Other_composer_key

(* Session-tab bindings (config/keybind.ts): ctrl+tab/alt+down
   next, ctrl+shift+tab/alt+up previous, alt+shift+down/up unread,
   ctrl+shift+t reopen, ctrl+i history forward. *)
let tab_key_of_event (event : Notty.Unescape.event) =
  match event with
  | `Key (`Tab, mods) when Tui_notty.has_mod mods `Ctrl ->
      Some
        (if Tui_notty.has_mod mods `Shift then Tui_sidebar.Ctrl_shift_tab
         else Tui_sidebar.Ctrl_tab)
  | `Key (`Arrow `Down, mods) when Tui_notty.has_mod mods `Meta ->
      Some
        (if Tui_notty.has_mod mods `Shift then Tui_sidebar.Alt_shift_down
         else Tui_sidebar.Alt_down)
  | `Key (`Arrow `Up, mods) when Tui_notty.has_mod mods `Meta ->
      Some
        (if Tui_notty.has_mod mods `Shift then Tui_sidebar.Alt_shift_up
         else Tui_sidebar.Alt_up)
  | `Key (`ASCII c, mods)
    when Tui_notty.has_mod mods `Ctrl && c >= '0' && c <= '9' ->
      Some
        (Tui_sidebar.Leader_digit
           (if c = '0' then 10 else Char.code c - Char.code '0'))
  | `Key (`ASCII ('i' | 'I'), mods)
    when Tui_notty.has_mod mods `Ctrl
         && not (Tui_notty.has_mod mods `Meta) ->
      Some Tui_sidebar.Ctrl_i
  | _ ->
      if Tui_notty.is_ctrl 't' event then
        match event with
        | `Key (`ASCII _, mods) when Tui_notty.has_mod mods `Shift ->
            Some Tui_sidebar.Ctrl_shift_t
        | _ -> None
      else None


(* Canonical keybind key string for a terminal event
   (config/keybind.ts notation: ctrl+p, shift+tab, alt+down,
   return, escape, pageup, plain characters). *)
let event_key_string (event : Notty.Unescape.event) =
  let mods_prefix mods =
    (if Tui_notty.has_mod mods `Ctrl then "ctrl+" else "")
    ^ (if Tui_notty.has_mod mods `Meta then "alt+" else "")
    ^ if Tui_notty.has_mod mods `Shift then "shift+" else ""
  in
  match event with
  | `Key (`ASCII ('M' | 'm'), mods)
    when Tui_notty.has_mod mods `Ctrl
         && not (Tui_notty.has_mod mods `Meta) ->
      Some "return"
  | `Key (`ASCII c, mods) ->
      let base =
        if c = ' ' then "space"
        else if
          Tui_notty.has_mod mods `Ctrl || Tui_notty.has_mod mods `Meta
        then String.make 1 (Char.lowercase_ascii c)
        else String.make 1 c
      in
      (* shift is carried by the character itself for plain text *)
      let mods =
        if
          (not (Tui_notty.has_mod mods `Ctrl))
          && not (Tui_notty.has_mod mods `Meta)
        then List.filter (fun m -> m <> `Shift) mods
        else mods
      in
      Some (mods_prefix mods ^ base)
  | `Key (`Uchar u, mods) ->
      Some (mods_prefix mods ^ Tui_notty.utf8_of_uchar u)
  | `Key (`Enter, mods) -> Some (mods_prefix mods ^ "return")
  | `Key (`Escape, mods) -> Some (mods_prefix mods ^ "escape")
  | `Key (`Tab, mods) -> Some (mods_prefix mods ^ "tab")
  | `Key (`Backspace, mods) -> Some (mods_prefix mods ^ "backspace")
  | `Key (`Delete, mods) -> Some (mods_prefix mods ^ "delete")
  | `Key (`Home, mods) -> Some (mods_prefix mods ^ "home")
  | `Key (`End, mods) -> Some (mods_prefix mods ^ "end")
  | `Key (`Page `Up, mods) -> Some (mods_prefix mods ^ "pageup")
  | `Key (`Page `Down, mods) -> Some (mods_prefix mods ^ "pagedown")
  | `Key (`Arrow `Up, mods) -> Some (mods_prefix mods ^ "up")
  | `Key (`Arrow `Down, mods) -> Some (mods_prefix mods ^ "down")
  | `Key (`Arrow `Left, mods) -> Some (mods_prefix mods ^ "left")
  | `Key (`Arrow `Right, mods) -> Some (mods_prefix mods ^ "right")
  | `Key (`Function n, mods) ->
      Some (mods_prefix mods ^ "f" ^ string_of_int n)
  | _ -> None

let bound state name event =
  match event_key_string event with
  | Some key -> Tui_keybind.matches state.screens.keybinds name key
  | None -> false

(* While a question form is pending, navigation keys still
   reach the session layer (original: the form is pending
   per session, tabs/dialogs stay reachable and returning
   re-shows it). Leader sequences open dialogs / switch
   tabs; tab-cycle bindings switch directly. *)
let form_navigation_key state event =
  leader_pending state
  || bound state "leader" event
  || List.exists
       (fun name -> bound state name event)
       [
         "command.palette.show";
         "session.list";
         "session.new";
         "open.menu";
         "session.page.up";
         "session.page.down";
         "session.line.up";
         "session.line.down";
         "session.half.page.up";
         "session.half.page.down";
         "session.first";
         "session.last";
         "model.cycle_recent";
         "model.cycle_recent_reverse";
         "model.cycle_favorite";
         "model.cycle_favorite_reverse";
       ]
  || List.exists
       (fun name -> bound state name event)
       [
         "session.tab.next";
         "session.tab.previous";
         "session.tab.next_unread";
         "session.tab.previous_unread";
         "session.tab.history.back";
         "session.tab.history.forward";
         "session.tab.select.1";
         "session.tab.select.2";
         "session.tab.select.3";
         "session.tab.select.4";
         "session.tab.select.5";
         "session.tab.select.6";
         "session.tab.select.7";
         "session.tab.select.8";
         "session.tab.select.9";
         "session.tab.select.10";
       ]


(* Plugin keymap layers (context/keymap.tsx createLayer): a layer
   is reachable when enabled, its target (if any) is focused, and
   its mode is global or the current input mode (base, modal
   under a dialog/panel, autocomplete while completing; custom
   modes are gated host-side by keymap.mode.push). Named commands
   use configured keybinds when present, else their bind string;
   bind:false never binds. Conflicts resolve by layer priority,
   then registration order. *)
let current_input_mode state =
  if state.dialog <> None || state.panel <> None
     || state.connect_view <> None
  then "modal"
  else if state.input.autocomplete <> None then "autocomplete"
  else "base"

let plugin_command_for_key state event =
  match event_key_string event with
  | None -> None
  | Some key ->
      let mode = current_input_mode state in
      let matches (c : Tui_dialog.command) =
        c.enabled && c.layer_enabled && c.layer_target_active
        && (c.layer_mode = "global" || c.layer_mode = mode)
        && not
             (List.exists
                (fun (d : Tui_dialog.command) -> d.id = c.id && not d.key_only)
                Tui_dialog.default_commands)
        &&
        let configured = Tui_keybind.keys_for state.screens.keybinds c.id in
        if c.key_only then
          List.exists (fun bound -> Tui_keybind.key_equal bound key) configured
        else if c.bind_disabled then false
        else if configured <> [] then
          List.exists (fun bound -> Tui_keybind.key_equal bound key) configured
        else c.shortcut <> "" && Tui_keybind.key_equal c.shortcut key
      in
      state.commands
      |> List.filter matches
      |> List.sort
        (fun (a : Tui_dialog.command) (b : Tui_dialog.command) ->
          compare b.layer_priority a.layer_priority)
      |> (function [] -> None | command :: _ -> Some command)

let step_tabs_key state key =
  let tabs, action = Tui_sidebar.step_tabs state.tabs key in
  let state = { state with tabs } in
  match action with
  | Tui_sidebar.Activate session_id -> (state, Activate_session session_id)
  | Tui_sidebar.Reopened session_id -> (state, Activate_session session_id)
  | Tui_sidebar.Closed session_id ->
      (state, Command ("session.tab.closed:" ^ session_id))
  | Tui_sidebar.No_tab_action -> (state, Continue)

(* session-tabs.tsx TabContextMenu onSelect *)
let run_tab_menu_action state index =
  match state.tab_menu with
  | None -> (state, Continue)
  | Some (_, _, session_id, title, _) ->
      let state = { state with tab_menu = None } in
      (match session_id with
       | Some id -> (
           match index with
           | 0 -> dispatch_command state "session.new"
           | 1 ->
               let text = Option.value title ~default:"" in
               ( open_panel
                   {
                     state with
                     rename_target = Some id;
                     rename_text = text;
                     rename_cursor = String.length text;
                   }
                   Rename,
                 Continue )
           | 2 ->
               ( show_toast state
                   (Tui_screens.toast_make
                      ~variant:Tui_screens.Toast_info
                      "Session ID copied to clipboard"),
                 Copy_selection id )
           | 3 ->
               let tabs, _ = Tui_sidebar.close_tab_by_id state.tabs id in
               ( { state with tabs; tab_hovered = None },
                 Command ("session.tab.closed:" ^ id) )
           | _ -> (state, Continue))
       | None -> (
           if index <= 0 then (state, Continue)
           else
             let closed =
               state.tabs.Tui_sidebar.closed
               |> List.filter
                    (fun (entry : Tui_sidebar.closed_tab) ->
                      not
                        (List.exists
                           (fun (tab : Tui_sidebar.tab) ->
                             tab.session_id = entry.tab.session_id)
                           state.tabs.Tui_sidebar.tabs))
               |> List.rev
               |> List.filteri (fun i _ -> i < 10)
             in
             match List.nth_opt closed (index - 1) with
             | None -> (state, Continue)
             | Some entry -> (
                 let stack, tabs, reopened =
                   Tui_sidebar.reopen_tab_by_id
                     state.tabs.Tui_sidebar.closed
                     state.tabs.Tui_sidebar.tabs entry.tab.session_id
                 in
                 match (tabs, reopened) with
                 | Some tabs, Some id ->
                     let tabs_state =
                       {
                         state.tabs with
                         Tui_sidebar.tabs;
                         closed = stack;
                       }
                     in
                     let tabs_state, _ =
                       Tui_sidebar.activate tabs_state id
                     in
                     ({ state with tabs = tabs_state }, Activate_session id)
                 | _ ->
                     ( {
                         state with
                         tabs =
                           { state.tabs with Tui_sidebar.closed = stack };
                       },
                       Continue ))))

(* bracketed paste / clipboard text: attachment paths become chips
   (resolvePastedAttachments), SVG folds as pasted text *)
let rec apply_paste_text state text =
  let video = state.screens.experiments_flag_enabled "rich_media" in
  match Prompt_attach.resolve_pasted ~video text with
  | None ->
      let state =
        if video then
          match Prompt_attach.oversized_video text with
          | Some file ->
              show_toast state
                (Tui_screens.toast_make ~variant:Tui_screens.Toast_warning
                   (Filename.basename file
                   ^ " is over the attachment size limit, so its path was \
                      pasted as text"))
          | None -> state
        else state
      in
      (* plain text: insert directly. Routing back through
         step_input (Paste) re-enters apply_paste_text and loops
         forever (test_tui_app hang, plain bracketed paste). *)
      let input, _ =
        Tui_input.step_with_candidates state.input (candidates_for state)
          (Tui_input.Paste text)
      in
      (sync_input { state with input }, Continue)
  | Some attachments ->
      let input =
        List.fold_left
          (fun input attachment ->
            match attachment with
            | Prompt_attach.Svg_text { content; filename } ->
                Tui_input.insert_pasted_chip input ~text:content
                  ~label:("[SVG: " ^ filename ^ "]")
            | Prompt_attach.File_data { uri; filename; path } -> (
                match Prompt_attach.label_for input.Tui_input.files uri with
                | Some label ->
                    Tui_input.insert_file_chip input ~uri
                      ~name:(Some filename) ~path:(Some path) ~label
                | None -> input))
          state.input attachments
      in
      (sync_input { state with input }, Continue)

and apply_clipboard state content =
  match content with
  | Prompt_attach.Image (mime, data) ->
      let uri = "data:" ^ mime ^ ";base64," ^ data in
      (match Prompt_attach.label_for state.input.Tui_input.files uri with
       | Some label ->
           let input =
             Tui_input.insert_file_chip state.input ~uri
               ~name:(Some "clipboard") ~path:None ~label
           in
           (sync_input { state with input }, Continue)
       | None -> (state, Continue))
  | Prompt_attach.Text text -> apply_paste_text state text

and step_input state key =
  match key with
  | Tui_input.Paste text -> apply_paste_text state text
  | Tui_input.Enter
    when String.trim state.input.Tui_input.text = ""
         && state.input.Tui_input.autocomplete = None
         && queued_for_current state <> [] ->
      (* onEmptySubmit: blank Enter steers the next queued prompt *)
      let index, entry = List.hd (queued_for_current state) in
      !pending_update_hook entry.pending_session_id entry.pending_id
        `Steer;
      let queued =
        List.mapi
          (fun i e ->
            if i = index then { e with pending_delivery = Steer } else e)
          state.queued
      in
      ({ state with queued }, Continue)
  | _ ->
  let submitted_mentions = state.input.Tui_input.mentions in
  let input, action =
    Tui_input.step_with_candidates state.input (candidates_for state) key
  in
  let state = sync_input { state with input } in
  match action with
  | Tui_input.Continue -> (state, Continue)
  | Tui_input.Exit -> (state, Exit)
  | Tui_input.Open_editor text -> (state, Open_editor text)
  | Tui_input.Run_command name -> dispatch_slash state name
  | Tui_input.Submit { text; mode; files } -> (
      (* prompt-history.jsonl append (history.tsx append) *)
      (match List.rev state.input.Tui_input.history with
       | entry :: _ ->
           ignore
             (Prompt_attach.append_history
                (Global_paths.current ()).Global_paths.state
                (List.rev (List.tl (List.rev state.input.Tui_input.history)))
                entry)
       | [] -> ());
      match mode with
      | Tui_input.Shell -> (state, Shell_command text)
      | Tui_input.Normal -> submit_prompt ~files ~mentions:submitted_mentions state text)

(* --- connect subview key handling --- *)

let connect_prompt_edit prompt key =
  let text = prompt.cp_text and cursor = prompt.cp_cursor in
  let cursor = max 0 (min cursor (String.length text)) in
  match key with
  | Tui_dialog.Backspace ->
      let before =
        Tui_dialog.drop_last_char (String.sub text 0 cursor)
      in
      Some
        {
          prompt with
          cp_text =
            before ^ String.sub text cursor (String.length text - cursor);
          cp_cursor = String.length before;
        }
  | Tui_dialog.Left ->
      let before =
        Tui_dialog.drop_last_char (String.sub text 0 cursor)
      in
      Some { prompt with cp_cursor = String.length before }
  | Tui_dialog.Right ->
      let rest = String.sub text cursor (String.length text - cursor) in
      let step =
        if rest = "" then 0
        else
          let head = Tui.truncate 1 rest in
          if head = "" then 1 else String.length head
      in
      Some { prompt with cp_cursor = cursor + step }
  | Tui_dialog.Home -> Some { prompt with cp_cursor = 0 }
  | Tui_dialog.End -> Some { prompt with cp_cursor = String.length text }
  | Tui_dialog.Char chars ->
      Some
        {
          prompt with
          cp_text =
            String.sub text 0 cursor ^ chars
            ^ String.sub text cursor (String.length text - cursor);
          cp_cursor = cursor + String.length chars;
        }
  | _ -> None

let connect_form_current form = connect_form_current_of form

let connect_form_finish state form =
  let answers =
    Connect.form_plan form.cf_fields form.cf_answers
    |> List.fold_left
         (fun answers -> function
           | `Default field -> (
               match field.Auth_login.default with
               | Some value -> (field.key, value) :: answers
               | None -> answers)
           | `Ask _ -> answers)
         form.cf_answers
  in
  match connect_integration state form.cf_integration with
  | None -> (close_connect state, Continue)
  | Some integration -> (
      let members = Connect.members integration state.integrations in
      let choices = Connect.choices members in
      match
        List.find_opt
          (fun choice ->
            Connect.method_value choice.Connect.method_ = form.cf_method)
          choices
      with
      | None -> (close_connect state, Continue)
      | Some choice ->
          (* The method view opens now; the executor receives the
             answers with the method and starts the attempt (key
             methods stash them for the key submit). *)
          let state, _action = open_connect_method_direct state choice in
          ( state,
            Connect_form_answer
              (form.cf_integration, form.cf_method, List.rev answers) ))

let connect_form_answer state form value =
  match connect_form_current form with
  | None -> connect_form_finish state form
  | Some field ->
      let answers =
        match value with
        | Some value -> (field.key, value) :: form.cf_answers
        | None -> form.cf_answers
      in
      let form =
        connect_form_init
          { form with cf_answers = answers; cf_done = field.key :: form.cf_done }
      in
      if connect_form_current form = None then
        connect_form_finish state form
      else (set_connect_view state (Some (Connect_form form)), Continue)

(* util/form.ts formLabel: title ?? (external ? url : key) *)
let form_field_label (field : Auth_login.form_field) =
  match field.title with
  | Some title when title <> "" -> title
  | _ ->
      if field.field_type = "external" then
        Option.value field.url ~default:field.key
      else field.key

(* DialogSelect filter for form select fields: fuzzy over row
   titles, returns original indices in result order *)
let form_filter_indices titles filter =
  if filter = "" then List.mapi (fun i _ -> i) titles
  else
    Fuzzy.go ~keys:(fun title -> [ Some title ])
      ~score_fn:(fun scores _ _ -> List.fold_left ( +. ) 0.0 scores)
      (String.lowercase_ascii filter) titles

let step_connect_form state form key =
  match connect_form_current form with
  | None -> connect_form_finish state form
  | Some field -> (
      let label = form_field_label field in
      ignore label;
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          if form.cf_editing && field.field_type = "multiselect" then
            (* multiselect customAnswer is its own DialogPrompt:
               esc cancels the whole form *)
            (close_connect state, Continue)
          else if form.cf_editing then
            ( set_connect_view state
                (Some (Connect_form { form with cf_editing = false })),
              Continue )
          else (close_connect state, Continue)
      | _ -> (
          match field.field_type with
          | "boolean" | "string" when field.options <> [] || field.field_type = "boolean" ->
              let options =
                if field.field_type = "boolean" then
                  Connect.boolean_options ~default:field.default
                  |> List.map (fun (title, value) ->
                         (title, Json.Bool value))
                else
                  List.map
                    (fun (value, title) -> (title, Json.String value))
                    field.options
              in
              let titles =
                List.map fst options
                @ (if field.custom then [ Connect.type_your_own_title ]
                   else [])
                @ if field.required then [] else [ Connect.skip_title ]
              in
              let visible = form_filter_indices titles form.cf_filter in
              let count = List.length visible in
              let selected_index =
                Option.value (List.nth_opt visible form.cf_selected)
                  ~default:(-1)
              in
              if form.cf_editing then
                let prompt =
                  {
                    cp_integration = form.cf_integration;
                    cp_title = form.cf_title;
                    cp_error = form.cf_error;
                    cp_text = form.cf_text;
                    cp_cursor = form.cf_cursor;
                  }
                in
                match key with
                | Tui_dialog.Enter ->
                    (* StringChoiceField submit: formValidateValue
                       gates, error stays under the rows. *)
                    let text = String.trim form.cf_text in
                    let value =
                      if text = "" then None else Some (Json.String text)
                    in
                    (match Connect.form_validate_value field value with
                     | Some error ->
                         ( set_connect_view state
                             (Some
                                (Connect_form
                                   { form with cf_error = Some error })),
                           Continue )
                     | None -> connect_form_answer state form value)
                | _ -> (
                    match connect_prompt_edit prompt key with
                    | Some prompt ->
                        let text = String.trim prompt.cp_text in
                        let value =
                          if text = "" then None
                          else Some (Json.String text)
                        in
                        let cf_error =
                          match form.cf_error with
                          | Some _
                            when Connect.form_validate_value field value
                                 = None ->
                              None
                          | error -> error
                        in
                        ( set_connect_view state
                            (Some
                               (Connect_form
                                  {
                                    form with
                                    cf_text = prompt.cp_text;
                                    cf_cursor = prompt.cp_cursor;
                                    cf_error;
                                  })),
                          Continue )
                    | None -> (state, Continue))
              else
                (match key with
                 | Tui_dialog.Up | Tui_dialog.Ctrl_p ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_selected =
                                   (if count = 0 then 0
                                    else
                                      (form.cf_selected + count - 1)
                                      mod count);
                               })),
                       Continue )
                 | Tui_dialog.Down | Tui_dialog.Ctrl_n ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_selected =
                                   (if count = 0 then 0
                                    else (form.cf_selected + 1) mod count);
                               })),
                       Continue )
                 | Tui_dialog.Enter ->
                     if
                       selected_index >= 0
                       && selected_index < List.length options
                     then
                       connect_form_answer state form
                         (Some (snd (List.nth options selected_index)))
                     else if field.custom
                             && selected_index = List.length options
                     then
                       ( set_connect_view state
                           (Some
                              (Connect_form { form with cf_editing = true })),
                         Continue )
                     else if selected_index >= 0 then
                       connect_form_answer state form None
                     else (state, Continue)
                 | Tui_dialog.Char text ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_filter = form.cf_filter ^ text;
                                 cf_selected = 0;
                               })),
                       Continue )
                 | Tui_dialog.Backspace ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_filter =
                                   Tui_dialog.drop_last_char form.cf_filter;
                                 cf_selected = 0;
                               })),
                       Continue )
                 | _ -> (state, Continue))
          | "multiselect" ->
              let options = field.options in
              let titles =
                List.map snd options
                @ (if field.custom then [ Connect.type_your_own_title ]
                   else [])
                @ [ Connect.continue_title ]
              in
              let visible = form_filter_indices titles form.cf_filter in
              let count = List.length visible in
              let selected_index =
                Option.value (List.nth_opt visible form.cf_selected)
                  ~default:(-1)
              in
              if form.cf_editing then
                let prompt =
                  {
                    cp_integration = form.cf_integration;
                    cp_title = form.cf_title;
                    cp_error = form.cf_error;
                    cp_text = form.cf_text;
                    cp_cursor = form.cf_cursor;
                  }
                in
                match key with
                | Tui_dialog.Enter ->
                    (* customAnswer: empty enter stays, value not
                       trimmed *)
                    if form.cf_text = "" then (state, Continue)
                    else
                      let value = form.cf_text in
                      let multi =
                        if List.mem value form.cf_multi then form.cf_multi
                        else form.cf_multi @ [ value ]
                      in
                      ( set_connect_view state
                          (Some
                             (Connect_form
                                {
                                  form with
                                  cf_multi = multi;
                                  cf_editing = false;
                                  cf_text = "";
                                  cf_cursor = 0;
                                })),
                        Continue )
                | _ -> (
                    match connect_prompt_edit prompt key with
                    | Some prompt ->
                        ( set_connect_view state
                            (Some
                               (Connect_form
                                  {
                                    form with
                                    cf_text = prompt.cp_text;
                                    cf_cursor = prompt.cp_cursor;
                                  })),
                          Continue )
                    | None -> (state, Continue))
              else
                (match key with
                 | Tui_dialog.Up | Tui_dialog.Ctrl_p ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_selected =
                                   (if count = 0 then 0
                                    else
                                      (form.cf_selected + count - 1)
                                      mod count);
                               })),
                       Continue )
                 | Tui_dialog.Down | Tui_dialog.Ctrl_n ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_selected =
                                   (if count = 0 then 0
                                    else (form.cf_selected + 1) mod count);
                               })),
                       Continue )
                 | Tui_dialog.Enter ->
                     if
                       selected_index >= 0
                       && selected_index < List.length options
                     then
                       let value = fst (List.nth options selected_index) in
                       (* maxItems disables unselected rows *)
                       if
                         (not (List.mem value form.cf_multi))
                         && (match field.max_items with
                             | Some max -> List.length form.cf_multi >= max
                             | None -> false)
                       then (state, Continue)
                       else
                         let multi =
                           if List.mem value form.cf_multi then
                             List.filter (( <> ) value) form.cf_multi
                           else form.cf_multi @ [ value ]
                         in
                         ( set_connect_view state
                             (Some
                                (Connect_form { form with cf_multi = multi })),
                           Continue )
                     else if field.custom
                             && selected_index = List.length options
                     then
                       ( set_connect_view state
                           (Some
                              (Connect_form { form with cf_editing = true })),
                         Continue )
                     else if selected_index < 0 then (state, Continue)
                     else
                       (* Continue is disabled while invalid *)
                       let value =
                         Json.Array
                           (List.map
                              (fun value -> Json.String value)
                              form.cf_multi)
                       in
                       if Connect.form_validate_value field (Some value) <> None
                       then (state, Continue)
                       else connect_form_answer state form (Some value)
                 | Tui_dialog.Char text ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_filter = form.cf_filter ^ text;
                                 cf_selected = 0;
                               })),
                       Continue )
                 | Tui_dialog.Backspace ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               {
                                 form with
                                 cf_filter =
                                   Tui_dialog.drop_last_char form.cf_filter;
                                 cf_selected = 0;
                               })),
                       Continue )
                 | _ -> (state, Continue))
          | "external" -> (
              (* DialogSelect search filters Open link / I finished
                 like every other select field; selection indexes
                 the visible rows *)
              let titles =
                [
                  Connect.open_link_title ~opened:form.cf_opened;
                  Connect.i_finished_title;
                ]
              in
              let visible = form_filter_indices titles form.cf_filter in
              let count = List.length visible in
              let selected_index =
                Option.value (List.nth_opt visible form.cf_selected)
                  ~default:(-1)
              in
              if form.cf_opening then (state, Continue)
              else
                match key with
                | Tui_dialog.Up | Tui_dialog.Ctrl_p ->
                    ( set_connect_view state
                        (Some
                           (Connect_form
                              {
                                form with
                                cf_selected =
                                  (if count = 0 then 0
                                   else
                                     (form.cf_selected + count - 1)
                                     mod count);
                              })),
                      Continue )
                | Tui_dialog.Down | Tui_dialog.Ctrl_n ->
                    ( set_connect_view state
                        (Some
                           (Connect_form
                              {
                                form with
                                cf_selected =
                                  (if count = 0 then 0
                                   else (form.cf_selected + 1) mod count);
                              })),
                      Continue )
                | Tui_dialog.Enter ->
                    if selected_index = 0 then
                      (* Opening link… replaces the select until
                         openUrl settles; opened flips only when
                         the executor reports success
                         (externalAnswer opened ||= result) *)
                      ( set_connect_view state
                          (Some
                             (Connect_form
                                { form with cf_opening = true })),
                        Connect_oauth_open
                          (Option.value field.url ~default:"") )
                    else if selected_index = 1 && form.cf_opened then
                      connect_form_answer state form
                        (Some (Json.Bool true))
                    else (state, Continue)
                | Tui_dialog.Char text ->
                    ( set_connect_view state
                        (Some
                           (Connect_form
                              {
                                form with
                                cf_filter = form.cf_filter ^ text;
                                cf_selected = 0;
                              })),
                      Continue )
                | Tui_dialog.Backspace ->
                    ( set_connect_view state
                        (Some
                           (Connect_form
                              {
                                form with
                                cf_filter =
                                  Tui_dialog.drop_last_char
                                    form.cf_filter;
                                cf_selected = 0;
                              })),
                      Continue )
                | _ -> (state, Continue))
          | _ ->
              (* text / number / integer prompt *)
              let prompt =
                {
                  cp_integration = form.cf_integration;
                  cp_title = form.cf_title;
                  cp_error = form.cf_error;
                  cp_text = form.cf_text;
                  cp_cursor = form.cf_cursor;
                }
              in
              (match key with
               | Tui_dialog.Enter ->
                   (* textAnswer: trim, empty optional skips,
                      number fields parse, formValidateValue gates
                      with the error under the description. *)
                   let text = String.trim form.cf_text in
                   let value =
                     if text = "" && not field.required then None
                     else
                       Some
                         (match field.field_type with
                          | "number" | "integer" -> (
                              match float_of_string_opt text with
                              | Some _ -> Json.Number text
                              | None -> Json.String text)
                          | _ -> Json.String text)
                   in
                   (match Connect.form_validate_value field value with
                    | Some error ->
                        ( set_connect_view state
                            (Some
                               (Connect_form
                                  { form with cf_error = Some error })),
                          Continue )
                    | None -> connect_form_answer state form value)
               | _ -> (
                   match connect_prompt_edit prompt key with
                   | Some prompt ->
                       let text = String.trim prompt.cp_text in
                       let value =
                         if text = "" && not field.required then None
                         else
                           Some
                             (match field.field_type with
                              | "number" | "integer" -> (
                                  match float_of_string_opt text with
                                  | Some _ -> Json.Number text
                                  | None -> Json.String text)
                              | _ -> Json.String text)
                       in
                       let cf_error =
                         match form.cf_error with
                         | Some _
                           when Connect.form_validate_value field value
                                = None ->
                             None
                         | error -> error
                       in
                       ( set_connect_view state
                           (Some
                              (Connect_form
                                 {
                                   form with
                                   cf_text = prompt.cp_text;
                                   cf_cursor = prompt.cp_cursor;
                                   cf_error;
                                 })),
                         Continue )
                   | None -> (state, Continue)))))

(* The DialogSelect a form field renders as (boolean/string
   options, multiselect, external); shared by the pixel image and
   the mouse layer so geometry cannot drift. String-choice custom
   and text fields render as their own views (None here). *)
let connect_form_dialog state form (field : Auth_login.form_field) =
  let title = form_field_label field in
  let tui = tui state in
  let build options =
    let dialog =
      Tui_dialog.create ~theme:tui.Tui.theme
        ~color_enabled:tui.Tui.color_enabled ~kind:Tui_dialog.Commands
        ~title ~title_placeholder:"Search" options
    in
    {
      dialog with
      Tui_dialog.selected = form.cf_selected;
      filter = form.cf_filter;
    }
  in
  match field.field_type with
  | "boolean" | "string"
    when (field.options <> [] || field.field_type = "boolean")
         && not (field.custom && field.field_type = "string") ->
      let options =
        if field.field_type = "boolean" then
          Connect.boolean_options ~default:field.default
          |> List.map (fun (label, value) ->
                 Tui_dialog.make_item ~value:(string_of_bool value)
                   ~title:label ())
        else
          List.map
            (fun (value, label) ->
              Tui_dialog.make_item ~value ~title:label
                ?description:
                  (List.assoc_opt value field.option_descriptions)
                ())
            field.options
      in
      let options =
        options
        @
        if field.required then []
        else [ Tui_dialog.make_item ~value:"" ~title:Connect.skip_title () ]
      in
      Some (build options)
  | "multiselect" when not form.cf_editing ->
      let invalid =
        Connect.form_validate_value field
          (Some
             (Json.Array
                (List.map (fun value -> Json.String value) form.cf_multi)))
      in
      let options =
        List.map
          (fun (value, label) ->
            Tui_dialog.make_item ~value
              ~title:
                (Printf.sprintf "[%s] %s"
                   (if List.mem value form.cf_multi then "x" else " ")
                   label)
              ?description:
                (List.assoc_opt value field.option_descriptions)
              ~disabled:
                (not (List.mem value form.cf_multi)
                && (match field.max_items with
                    | Some max -> List.length form.cf_multi >= max
                    | None -> false))
              ())
          field.options
        @ (if field.custom then
             [
               Tui_dialog.make_item ~value:"\000custom"
                 ~title:Connect.type_your_own_title ();
             ]
           else [])
        @ [
            Tui_dialog.make_item ~value:"\000continue"
              ~title:Connect.continue_title ?description:invalid
              ~disabled:(invalid <> None) ();
          ]
      in
      Some (build options)
  | "external" ->
      let options =
        [
          Tui_dialog.make_item ~value:"open"
            ~title:(Connect.open_link_title ~opened:form.cf_opened)
            ?description:field.url ();
          Tui_dialog.make_item ~value:"finished"
            ~title:Connect.i_finished_title
            ?description:field.description
            ~disabled:(not form.cf_opened) ();
        ]
      in
      Some (build options)
  | _ -> None

let step_connect_view state view key =
  match view with
  | Connect_accounts { integration_id; dialog; deleting } -> (
      let refresh deleting selected =
        match connect_integration state integration_id with
        | None -> close_connect state
        | Some integration ->
            let members = Connect.members integration state.integrations in
            let choices = Connect.choices members in
            let tui = tui state in
            let dialog =
              Connect.accounts_dialog ~theme:tui.Tui.theme
                ~color_enabled:tui.Tui.color_enabled
                ~new_designs:(new_designs state) ?deleting ~selected
                members choices
            in
            set_connect_view state
              (Some (Connect_accounts { integration_id; dialog; deleting }))
      in
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | Tui_dialog.Char "r" when false -> (state, Continue)
      | _ -> (
          let selected =
            match Tui_dialog.selected_option dialog with
            | Some item -> item.Tui_dialog.value
            | None -> "add"
          in
          (* ctrl+r rename / ctrl+d delete arrive as Char with the
             control byte through dialog_key_of_event *)
          match key with
          | Tui_dialog.Ctrl_r ->
              (* rename action hidden/disabled for identity accounts *)
              let identity =
                match connect_integration state integration_id with
                | Some integration ->
                    let members =
                      Connect.members integration state.integrations
                    in
                    Connect.accounts members
                    |> List.find_opt (fun account ->
                           account.Connect.credential_id = selected)
                    |> Option.map (fun account -> account.Connect.identity)
                    |> Option.join
                | None -> None
              in
              if selected = "add" || identity <> None then
                (state, Continue)
              else
                let label =
                  match connect_integration state integration_id with
                  | Some integration ->
                      let members =
                        Connect.members integration state.integrations
                      in
                      Connect.accounts members
                      |> List.find_opt (fun account ->
                             account.Connect.credential_id = selected)
                      |> Option.map (fun account -> account.Connect.label)
                      |> Option.value ~default:""
                  | None -> ""
                in
                ( set_connect_view state
                    (Some
                       (Connect_rename_account
                          {
                            integration_id;
                            credential_id = selected;
                            text = label;
                            cursor = String.length label;
                          })),
                  Continue )
          | Tui_dialog.Ctrl_d ->
              if selected = "add" then (state, Continue)
              else if deleting <> Some selected then
                (refresh (Some selected) selected, Continue)
              else
                ( refresh None "add",
                  Connect_account_delete selected )
          | _ -> (
              let dialog, action = Tui_dialog.step dialog key in
              match action with
              | Tui_dialog.Close -> (close_connect state, Continue)
              | Tui_dialog.Select value ->
                  if value = "add" then
                    match connect_integration state integration_id with
                    | Some integration ->
                        open_connect_methods state integration
                    | None -> (close_connect state, Continue)
                  else
                    let account =
                      match connect_integration state integration_id with
                      | Some integration ->
                          let members =
                            Connect.members integration state.integrations
                          in
                          Connect.accounts members
                          |> List.find_opt (fun account ->
                                 account.Connect.credential_id = value)
                      | None -> None
                    in
                    (match account with
                     | None -> (state, Continue)
                     | Some account -> (
                         match Connect.account_select account with
                         | Connect.Open_status_url url ->
                             (state, Connect_oauth_open url)
                         | Connect.Reconnect member_id -> (
                             match connect_integration state integration_id with
                             | Some integration ->
                                 let members =
                                   Connect.members integration
                                     state.integrations
                                 in
                                 let choices =
                                   Connect.choices members
                                   |> List.filter (fun choice ->
                                          choice.Connect.integration.id
                                          = member_id)
                                 in
                                 open_connect_methods ~choices state
                                   integration
                             | None -> (state, Continue))
                         | Connect.Activate credential_id ->
                             (state, Connect_account_activate credential_id)
                         | Connect.Already_active -> (state, Continue)))
              | Tui_dialog.Continue ->
                  let selected =
                    match Tui_dialog.selected_option dialog with
                    | Some item -> item.Tui_dialog.value
                    | None -> selected
                  in
                  (refresh None selected, Continue))))
  | Connect_methods { integration_id; dialog } -> (
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | _ -> (
          let dialog, action = Tui_dialog.step dialog key in
          match action with
          | Tui_dialog.Close -> (close_connect state, Continue)
          | Tui_dialog.Select value -> (
              match connect_integration state integration_id with
              | None -> (close_connect state, Continue)
              | Some integration ->
                  let members =
                    Connect.members integration state.integrations
                  in
                  let choices = Connect.choices members in
                  (match
                     List.find_opt
                       (fun choice ->
                         choice.Connect.integration.id ^ "\n"
                         ^ Connect.method_value choice.Connect.method_
                         = value)
                       choices
                   with
                   | Some choice -> open_connect_method state choice
                   | None -> (state, Continue)))
          | Tui_dialog.Continue ->
              ( set_connect_view state
                  (Some (Connect_methods { integration_id; dialog })),
                Continue )))
  | Connect_key prompt -> (
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | Tui_dialog.Enter -> (
          match Connect.key_submit prompt.cp_text with
          | Some key_value ->
              (state, Connect_key_submit (prompt.cp_integration, key_value))
          | None -> (state, Continue))
      | _ -> (
          match connect_prompt_edit prompt key with
          | Some prompt ->
              (set_connect_view state (Some (Connect_key prompt)), Continue)
          | None -> (state, Continue)))
  | Connect_oauth { attempt; _ } -> (
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | Tui_dialog.Enter when new_designs state -> (
          match attempt with
          | Some attempt -> (state, Connect_oauth_open attempt.url)
          | None -> (state, Continue))
      | Tui_dialog.Char "o" when not (new_designs state) -> (
          match attempt with
          | Some attempt -> (state, Connect_oauth_open attempt.url)
          | None -> (state, Continue))
      | Tui_dialog.Char "c" -> (
          match attempt with
          | Some attempt ->
              (state, Connect_oauth_copy (Connect.copy_value attempt))
          | None -> (state, Continue))
      | _ -> (state, Continue))
  | Connect_oauth_code (prompt, attempt) -> (
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | Tui_dialog.Enter -> (
          match Connect.code_submit prompt.cp_text with
          | Some code ->
              ( state,
                Connect_oauth_complete (prompt.cp_integration, code) )
          | None -> (state, Continue))
      | _ -> (
          match connect_prompt_edit prompt key with
          | Some prompt ->
              ( set_connect_view state
                  (Some (Connect_oauth_code (prompt, attempt))),
                Continue )
          | None -> (state, Continue)))
  | Connect_oauth_paste (prompt, attempt) -> (
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | Tui_dialog.Tab ->
          (state, Connect_oauth_copy attempt.url)
      | Tui_dialog.Enter -> (
          match Connect.paste_submit prompt.cp_text with
          | `Open -> (state, Connect_oauth_open attempt.url)
          | `Complete code ->
              ( state,
                Connect_oauth_complete (prompt.cp_integration, code) ))
      | _ -> (
          match connect_prompt_edit prompt key with
          | Some prompt ->
              ( set_connect_view state
                  (Some (Connect_oauth_paste (prompt, attempt))),
                Continue )
          | None -> (state, Continue)))
  | Connect_command _ -> (
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | _ -> (state, Continue))
  | Connect_rename_account rename -> (
      let prompt =
        {
          cp_integration = rename.integration_id;
          cp_title = Connect.rename_title;
          cp_error = None;
          cp_text = rename.text;
          cp_cursor = rename.cursor;
        }
      in
      match key with
      | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
          (close_connect state, Continue)
      | Tui_dialog.Enter -> (
          match Connect.rename_label rename.text with
          | Some label ->
              ( close_connect state,
                Connect_account_rename (rename.credential_id, label) )
          | None -> (state, Continue))
      | _ -> (
          match connect_prompt_edit prompt key with
          | Some prompt ->
              ( set_connect_view state
                  (Some
                     (Connect_rename_account
                        {
                          rename with
                          text = prompt.cp_text;
                          cursor = prompt.cp_cursor;
                        })),
                Continue )
          | None -> (state, Continue)))
  | Connect_form form -> step_connect_form state form key

(* --- connect subview mouse layer ---
   DialogSelect rows/footer/backdrop for accounts, methods and
   form selects; OAuthView footer copy/open + link rows;
   DialogPrompt Submit/backdrop; StringChoiceField numbered rows
   and footer. notty Drag is the hover-move. *)
let step_connect_mouse state view kind ~x ~y =
  let w = width state and h = height state in
  let theme = (tui state).Tui.theme in
  let mouse_kind =
    match kind with
    | `Drag -> Some Tui_dialog.Mouse_move
    | `Press `Left -> Some Tui_dialog.Mouse_down
    | `Release -> Some Tui_dialog.Mouse_up
    | _ -> None
  in
  let state, scroll_delta =
    match kind with
    | `Press (`Scroll direction) ->
        let state, delta = scroll_step state direction in
        (state, Some delta)
    | _ -> (state, None)
  in
  (* medium prompt/dialog box shared geometry *)
  let bw = Tui_pixel.box_width ~width:w Tui_dialog.Medium in
  let box_x = max 0 ((w - bw) / 2) in
  let box_y = int_of_float (Float.ceil (float_of_int h /. 4.0)) in
  let inner = max 0 (bw - (2 * Tui_dialog.dialog_inset)) in
  let backdrop_close =
    kind = `Release
    && (x < box_x || x >= box_x + bw || y < box_y
       || (y = box_y + 1
           && x >= box_x + bw - Tui_dialog.dialog_inset - 3
           && x < box_x + bw - Tui_dialog.dialog_inset))
  in
  let wrap_lines text = Tui_dialog.wrap_line_count (max 1 inner) text in
  let description_height parts =
    match parts with
    | [] -> 0
    | _ ->
        List.fold_left ( + ) 0 parts + (List.length parts - 1) + 1
  in
  let prompt_mouse description_parts =
    let lay = Tui_pixel.prompt_layout ~width:w ~height:h () in
    let button_y =
      lay.prompt_button_y + description_height description_parts
    in
    match kind with
    | `Release
      when y = button_y && x >= lay.prompt_button_x
           && x < lay.prompt_button_x + lay.prompt_button_width ->
        step_connect_view state view Tui_dialog.Enter
    | _ when backdrop_close -> (close_connect state, Continue)
    | _ -> (state, Continue)
  in
  match view with
  | ( Connect_accounts { integration_id; dialog; deleting = _ }
    | Connect_methods { integration_id; dialog } ) -> (
      let deleting =
        match view with
        | Connect_accounts { deleting; _ } -> deleting
        | _ -> None
      in
      let footer_hover =
        Tui_dialog.footer_action_at ~width:w ~height:h dialog ~x ~y
      in
      let state = { state with footer_hover } in
      match scroll_delta with
      | Some delta ->
          let dialog = Tui_dialog.move dialog delta in
          let view =
            match view with
            | Connect_accounts _ ->
                Connect_accounts { integration_id; dialog; deleting }
            | _ -> Connect_methods { integration_id; dialog }
          in
          (set_connect_view state (Some view), Continue)
      | None -> (
          match mouse_kind with
          | None -> (state, Continue)
          | Some mouse_kind -> (
              let dialog, action =
                Tui_dialog.mouse_step ~width:w ~height:h dialog
                  mouse_kind ~x ~y
              in
              let view =
                match view with
                | Connect_accounts _ ->
                    Connect_accounts { integration_id; dialog; deleting }
                | _ -> Connect_methods { integration_id; dialog }
              in
              let state = set_connect_view state (Some view) in
              match action with
              | Tui_dialog.Mouse_continue -> (state, Continue)
              | Tui_dialog.Mouse_close -> (close_connect state, Continue)
              | Tui_dialog.Mouse_select _ ->
                  step_connect_view state view Tui_dialog.Enter
              | Tui_dialog.Mouse_footer index -> (
                  match
                    (if index < 0 then None
                     else List.nth_opt dialog.footer_actions index)
                  with
                  | Some (_, "ctrl+r") ->
                      step_connect_view state view Tui_dialog.Ctrl_r
                  | Some (_, "ctrl+d") ->
                      step_connect_view state view Tui_dialog.Ctrl_d
                  | _ -> (state, Continue)))))
  | Connect_key prompt ->
      prompt_mouse
        (match prompt.cp_error with
         | Some error -> [ wrap_lines error ]
         | None -> [])
  | Connect_oauth_code (prompt, attempt)
  | Connect_oauth_paste (prompt, attempt) ->
      let paste =
        match view with Connect_oauth_paste _ -> true | _ -> false
      in
      prompt_mouse
        ([ wrap_lines attempt.instructions ]
        @ (match attempt.notice with
           | Some notice -> [ wrap_lines notice ]
           | None -> [])
        @ [ List.length (Connect.link_rows ~terminal_width:w attempt.url) ]
        @ (if paste then [ wrap_lines Connect.paste_waiting_text ] else [])
        @
        match prompt.cp_error with
        | Some error -> [ wrap_lines error ]
        | None -> [])
  | Connect_rename_account _ -> prompt_mouse []
  | Connect_oauth { attempt; message; _ } -> (
      match attempt with
      | None ->
          if backdrop_close then (close_connect state, Continue)
          else (state, Continue)
      | Some attempt ->
          let footer_hover =
            Tui_pixel.connect_oauth_footer_at ~theme ~width:w ~height:h
              ~attempt ~message ~x ~y
          in
          let state = { state with footer_hover } in
          (match kind with
           | `Release -> (
               match footer_hover with
               | Some 0 ->
                   ( state,
                     Connect_oauth_copy (Connect.copy_value attempt) )
               | Some _ -> (state, Connect_oauth_open attempt.url)
               | None ->
                   if
                     Tui_pixel.connect_oauth_link_at ~theme ~width:w
                       ~height:h ~attempt ~message ~x ~y
                   then (state, Connect_oauth_open attempt.url)
                   else if backdrop_close then
                     (close_connect state, Continue)
                   else (state, Continue))
           | _ -> (state, Continue)))
  | Connect_command _ ->
      (* large dialog, esc close label *)
      let bw = Tui_pixel.box_width ~width:w Tui_dialog.Large in
      let box_x = max 0 ((w - bw) / 2) in
      if
        kind = `Release
        && (x < box_x || x >= box_x + bw || y < box_y
           || (y = box_y + 1
               && x >= box_x + bw - Tui_dialog.dialog_inset - 3
               && x < box_x + bw - Tui_dialog.dialog_inset))
      then (close_connect state, Continue)
      else (state, Continue)
  | Connect_form form when form.cf_opening ->
      if backdrop_close then (close_connect state, Continue)
      else (state, Continue)
  | Connect_form form -> (
      match connect_form_current form with
      | None ->
          if backdrop_close then (close_connect state, Continue)
          else (state, Continue)
      | Some field -> (
          match connect_form_dialog state form field with
          | Some dialog -> (
              let footer_hover =
                Tui_dialog.footer_action_at ~width:w ~height:h dialog ~x ~y
              in
              let state = { state with footer_hover } in
              match scroll_delta with
              | Some delta ->
                  let count = List.length (Tui_dialog.visible_options dialog) in
                  let selected =
                    max 0 (min (count - 1) (form.cf_selected + delta))
                  in
                  ( set_connect_view state
                      (Some
                         (Connect_form
                            { form with cf_selected = selected })),
                    Continue )
              | None -> (
                  match mouse_kind with
                  | None -> (state, Continue)
                  | Some mouse_kind -> (
                      let dialog, action =
                        Tui_dialog.mouse_step ~width:w ~height:h dialog
                          mouse_kind ~x ~y
                      in
                      let form =
                        { form with cf_selected = dialog.selected }
                      in
                      let state =
                        set_connect_view state (Some (Connect_form form))
                      in
                      match action with
                      | Tui_dialog.Mouse_continue -> (state, Continue)
                      | Tui_dialog.Mouse_close ->
                          (close_connect state, Continue)
                      | Tui_dialog.Mouse_select _ ->
                          step_connect_form state form Tui_dialog.Enter
                      | Tui_dialog.Mouse_footer _ -> (state, Continue))))
          | None ->
              if
                field.field_type = "string" && field.options <> []
                && field.custom
              then
                (* StringChoiceField numbered rows *)
                let rows = field.options in
                let body_y =
                  box_y + 3
                  + (match field.description with
                     | Some text -> wrap_lines text + 1
                     | None -> 0)
                in
                let row_at =
                  if x < box_x + Tui_dialog.dialog_inset
                     || x >= box_x + bw - Tui_dialog.dialog_inset
                  then None
                  else
                    (* entries: option rows gap-separated, custom
                       and skip appended directly (render shape) *)
                    let option_y index = body_y + (2 * index) in
                    let custom_y =
                      if rows = [] then body_y
                      else option_y (List.length rows - 1) + 1
                    in
                    if y >= body_y && y < custom_y && (y - body_y) mod 2 = 0
                    then Some ((y - body_y) / 2)
                    else if y = custom_y then Some (List.length rows)
                    else if (not field.required) && y = custom_y + 1 then
                      Some (List.length rows + 1)
                    else None
                in
                (match (kind, row_at) with
                 | (`Drag | `Press `Left), Some index ->
                     ( set_connect_view state
                         (Some
                            (Connect_form
                               { form with cf_selected = index })),
                       Continue )
                 | `Release, Some index ->
                     let form = { form with cf_selected = index } in
                     let state =
                       set_connect_view state (Some (Connect_form form))
                     in
                     if form.cf_editing then
                       (* editing: custom row submit, others back *)
                       if index = List.length rows then
                         step_connect_form state form Tui_dialog.Enter
                       else
                         ( set_connect_view state
                             (Some
                                (Connect_form
                                   { form with cf_editing = false })),
                           Continue )
                     else step_connect_form state form Tui_dialog.Enter
                 | _ when backdrop_close ->
                     if form.cf_editing then
                       ( set_connect_view state
                           (Some
                              (Connect_form
                                 { form with cf_editing = false })),
                         Continue )
                     else (close_connect state, Continue)
                 | _ -> (state, Continue))
              else
                (* text / multiselect custom prompt *)
                prompt_mouse
                  ((match field.description with
                    | Some text -> [ wrap_lines text ]
                    | None -> [])
                  @
                  match form.cf_error with
                  | Some error -> [ wrap_lines error ]
                  | None -> [])))


(* --- feature dialog key steps --- *)

let go_upsell_step_selected selected by =
  let actions = Tui_screens.go_upsell_actions in
  let index =
    let rec find i = function
      | [] -> 2
      | action :: _ when action = selected -> i
      | _ :: rest -> find (i + 1) rest
    in
    find 0 actions
  in
  let n = List.length actions in
  if n = 0 then selected
  else List.nth actions (((index + by) mod n + n) mod n)

(* DialogGoUpsell.run: subscribe opens the Go URL and replaces
   with the connect dialog; don't show again reports and clears;
   dismiss just clears *)
let go_upsell_run state action =
  if action = "subscribe" then
    ( open_go_upsell_connect state,
      Go_upsell_action action )
  else (close_dialog state, Go_upsell_action action)

let go_connect_copy_value attempt =
  match attempt.Tui_screens.go_instructions with
  | Some instructions when Tui_screens.go_upsell_has_code instructions ->
      (* OAUTH_CODE match text *)
      let is_code_char c =
        (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
      in
      let n = String.length instructions in
      let run i =
        let rec go j =
          if j < n && is_code_char instructions.[j] then go (j + 1)
          else j
        in
        go i - i
      in
      let rec search i =
        if i >= n then attempt.go_url
        else if is_code_char instructions.[i] then
          let first = run i in
          if
            first >= 4 && i + first < n && instructions.[i + first] = '-'
          then
            let second = run (i + first + 1) in
            if second >= 4 && second <= 5 then
              String.sub instructions i (first + 1 + second)
            else search (i + first)
          else search (i + first)
        else search (i + 1)
      in
      search 0
  | _ -> attempt.go_url

let export_rows options =
  [ "format"; "location" ]
  @
  match options.Tui_screens.export_format with
  | Tui_screens.Export_markdown -> [ "thinking"; "tools" ]
  | Tui_screens.Export_json -> [ "sanitize" ]

let export_change options row =
  let open Tui_screens in
  match row with
  | "format" ->
      {
        options with
        export_format =
          (match options.export_format with
           | Export_markdown -> Export_json
           | Export_json -> Export_markdown);
      }
  | "location" ->
      {
        options with
        export_location =
          (match options.export_location with
           | Export_project -> Export_temp
           | Export_temp -> Export_project);
      }
  | "thinking" ->
      { options with export_thinking = not options.export_thinking }
  | "tools" -> { options with export_tools = not options.export_tools }
  | "sanitize" ->
      { options with export_sanitize = not options.export_sanitize }
  | _ -> options

let export_legacy_order options =
  (match options.Tui_screens.export_format with
   | Tui_screens.Export_markdown ->
       [ "markdown"; "json"; "thinking"; "tools" ]
   | Tui_screens.Export_json -> [ "markdown"; "json"; "sanitize" ])
  @ [ "copy"; "export" ]

let cycle_in order current by =
  let n = List.length order in
  let index =
    let rec find i = function
      | [] -> 0
      | item :: _ when item = current -> i
      | _ :: rest -> find (i + 1) rest
    in
    find 0 order
  in
  if n = 0 then current
  else List.nth order (((index + by) mod n + n) mod n)

(* scrollbox keys shared by btw/goal/execute (useKeyboard /
   Keymap modal layers): up/down (+j/k where the original binds
   them), pageup/pagedown by maxHeight, home/end *)
let panel_scroll state kind ~total ~max_height ~vim_keys key =
  match
    Tui_screens.scroll_step ~page:max_height ~vim_keys
      state.screen_scroll total max_height key
  with
  | Some offset ->
      (open_panel { state with screen_scroll = offset } kind, Continue)
  | None -> (state, Continue)


(* Rendered text of a feature panel (for mouse label/link
   hit-testing; the pixel image is the same one image_of_state
   shows, over a blank base) *)
let styled ?color state =
  Tui_theme.style
    ~enabled:(Option.value color ~default:(tui state).Tui.color_enabled)

let autocomplete_lines ?color ~width state =
  match state.input.autocomplete with
  | None -> []
  | Some ac ->
      let theme = (tui state).Tui.theme in
      let bg = theme.background_raised_base in
      let line fg bold visible =
        (* autocomplete.tsx: right border in border.base *)
        let inner = max 1 (width - 1) in
        let visible = Tui.truncate inner visible in
        styled ?color state ~fg ~bg ~bold visible
        ^ styled ?color state ~bg
            (String.make (max 0 (inner - Tui.text_width visible)) ' ')
        ^ styled ?color state ~fg:theme.border_base ~bg "┃"
      in
      if ac.options = [] then
        [
          line theme.text_muted false
            ("  " ^ Tui_input.autocomplete_empty_message ac.mode);
        ]
      else
        (* autocomplete.tsx scrollbox: height min(10,count), the
           selected row is always revealed (window follows it) *)
        let total = List.length ac.options in
        let start =
          if ac.selected < 10 then 0
          else min (ac.selected - 9) (max 0 (total - 10))
        in
        ac.options
        |> List.filteri (fun i _ -> i >= start && i < start + 10)
        |> List.mapi (fun offset (option : Tui_input.completion_option) ->
               let i = start + offset in
               let selected = i = ac.selected in
               let collapse text =
                 text |> String.split_on_char ' '
                 |> List.filter (fun part -> part <> "")
                 |> String.concat " "
               in
               let description =
                 match option.description with
                 | Some description -> " " ^ collapse description
                 | None -> ""
               in
               let kind =
                 match option.kind with
                 | Tui_input.OSkill -> " skill"
                 | Tui_input.OAgent -> " agent"
                 | Tui_input.OReference -> " reference"
                 | Tui_input.OFile | Tui_input.OCommand -> ""
               in
               let bg =
                 if selected then
                   theme.background_action_primary.focused
                 else bg
               in
               let inner = max 1 (width - 1) in
               let visible =
                 Tui.truncate inner
                   ("┃ " ^ option.display
                    ^ description ^ kind)
               in
               styled ?color state ~fg:theme.text_base ~bg
                 ~bold:selected visible
               ^ styled ?color state ~bg
                   (String.make
                      (max 0 (inner - Tui.text_width visible))
                      ' ')
               ^ styled ?color state ~fg:theme.border_base ~bg "┃")

(* Prompt area from the input state: multiline textarea lines
   (maxHeight max(6, height/3), component/prompt), metadata row,
   bottomLeft ╹. Same border/padding/background as Tui.prompt_lines. *)
let prompt_lines ?color ~width ~height state =
  let tui = tui state in
  let theme = tui.Tui.theme in
  let padding = if width < 44 then 1 else 2 in
  let inner = max 0 (width - 1 - padding) in
  let bg = Tui_theme.decrease theme theme.background_raised_base 1 in
  (* prompt/index.tsx muted: leader pending mutes border + text *)
  let leader_muted = leader_pending state in
  let border_color =
    if leader_muted then theme.border_base
    else
      match state.input.mode with
      | Tui_input.Shell -> Tui_theme.hue_get theme.hue.purple 400
      | Tui_input.Normal -> Tui.agent_color tui
  in
  let line visible rendered =
    styled ?color state ~fg:border_color ~bg "┃"
    ^ styled ?color state ~bg
        (String.make padding ' ' ^ rendered
         ^ String.make (max 0 (inner - Tui.text_width visible)) ' ')
  in
  let text_lines =
    if state.input.text = "" then
      (* placeholders are passed only by routes/home.tsx; the
         session prompt has none *)
      let placeholder =
        if is_home state then Tui.placeholder_text tui else ""
      in
      [
        line
          (Tui.truncate inner placeholder)
          (styled ?color state ~fg:theme.text_muted ~bg
             (Tui.truncate inner placeholder));
      ]
    else
      let visual = prompt_visual ~prompt_width:width ~height state in
      visual.pv_rows
      |> List.filteri (fun i _ ->
             i >= visual.pv_start
             && i < visual.pv_start + visual.pv_shown)
      |> List.map (fun visible ->
             line visible
               (styled ?color state
                  ~fg:
                    (if leader_muted then theme.text_muted
                     else theme.text_base)
                  ~bg visible))
  in
  let metadata_visible = Tui.truncate inner (Tui.metadata_line tui) in
  (* component/prompt: textarea padding rows above/below the input;
     placeholder shows only while the input is empty, typing replaces
     it (textarea placeholder semantics) *)
  line "" "" :: text_lines
  @ [
      line "" "";
      line metadata_visible
        (if metadata_visible = Tui.metadata_line tui then
           Tui.metadata_segments ?color tui
         else
           styled ?color state ~fg:theme.text_muted ~bg metadata_visible);
      styled ?color state ~fg:bg
        ("╹"
        ^ String.concat "" (List.init (max 0 (width - 1)) (fun _ -> "▀")));
    ]

(* External plugin slots: claims resolve through the original
   slot-tree policy (plugin/structure.ts via Tui_slot) against the
   mounted paths for this route, then compose around the host
   children exactly as plugin/render.tsx Slot does: before
   siblings, replace takeover or prepend+children+append, after
   siblings. Claim text carries the host-extracted JSX layout and
   ANSI style. *)
let slot_resolved state =
  Tui_slot.resolve
    ~paths:
      (Tui_slot.mounted_paths ~home:(is_home state)
         ~sidebar:state.sidebar.visible)
    (List.map
       (fun (placement, path, text) -> { Tui_slot.placement; path; text })
       state.screens.plugin_slot_texts)

let slot_compose state path children =
  Tui_slot.compose_lines (slot_resolved state) path children

let slot_compose_inline state path children =
  Tui_slot.compose_inline (slot_resolved state) path children

(* panel-host.tsx Slot input for the current frame: panel
   name/presentation from ui.panel.open, focused = activePane
   right. Width: the original passes width only on the
   session.panel slot (right-pane width); app/home.footer/
   session.composer.top slots carry no width, so a full-row
   claim aligns against the terminal. Our single slot_render
   input therefore reports the pane width while a panel is
   open and the full terminal width otherwise -- never the
   sidebar width, which misplaced middle/right claims. *)
let plugin_slot_input state : Tui_plugin_js.slot_input =
  let name, presentation =
    match state.screens.plugin_panel with
    | Some (_, name, presentation) -> (name, presentation)
    | None -> ("", "panel")
  in
  {
    Tui_plugin_js.session_id = (tui state).Tui.session.Session.id;
    name;
    width =
      (match state.screens.plugin_panel with
       | Some _ -> (layout state).sidebar_width
       | None -> width state);
    presentation;
    focused = state.plugin_panel_focused;
  }

(* Apply a slot re-render: fresh claim texts plus the render
   input callbacks (focus/close/toggleFullscreen). *)
let apply_plugin_slots state texts events =
  let state =
    {
      state with
      screens = { state.screens with plugin_slot_texts = texts };
    }
  in
  List.fold_left
    (fun state event ->
      match event with
      | Tui_plugin_js.Panel_focus ->
          if state.screens.plugin_panel <> None then
            { state with plugin_panel_focused = true }
          else state
      | Tui_plugin_js.Panel_close ->
          {
            state with
            screens = { state.screens with plugin_panel = None };
            plugin_panel_focused = false;
          }
      | Tui_plugin_js.Panel_toggle presentation -> (
          match state.screens.plugin_panel with
          | Some (plugin, name, _) ->
              {
                state with
                screens =
                  {
                    state.screens with
                    plugin_panel = Some (plugin, name, presentation);
                  };
              }
          | None -> state))
    state events

(* Autocomplete overlay (autocomplete.tsx position absolute,
   top = prompt y - height): splice its rows over the rows
   immediately above the prompt instead of inserting them into
   the layout, so the prompt and its bottom border stay fixed
   while typing opens/closes/changes the completion list. *)
let overlay_autocomplete ~prompt_start autocomplete lines =
  let n = List.length autocomplete in
  if n = 0 then lines
  else
    let shown = min n prompt_start in
    let rows =
      List.filteri (fun i _ -> i >= n - shown) autocomplete
    in
    List.mapi
      (fun i line ->
        if i >= prompt_start - shown && i < prompt_start then
          List.nth rows (i - (prompt_start - shown))
        else line)
      lines

(* routes/session/form.tsx FormPrompt: replaces the prompt,
   raised background, left primary border, tabs or Field x of N,
   numbered rows, review tab, footer hints row. *)
let form_lines ?color ~width state (view : Form_present.view) =
  let theme = (tui state).Tui.theme in
  let color =
    Option.value color ~default:(tui state).Tui.color_enabled
  in
  let raised = theme.Tui_theme.background_raised_base in
  let styled ?fg ?bg ?(bold = false) text =
    Tui_theme.style ~enabled:color ?fg ?bg ~bold text
  in
  let base = theme.Tui_theme.text_base in
  let muted = theme.Tui_theme.text_muted in
  let ff = theme.Tui_theme.text_formfield in
  (* segments are (text, fg, bold) *)
  let row segments =
    let visible =
      List.fold_left (fun acc (t, _, _) -> acc + Tui.text_width t) 1 segments
    in
    styled
      ~fg:theme.Tui_theme.background_action_primary.focused
      ~bg:raised "\u{2503}"
    ^ String.concat ""
        (List.map
           (fun (text, fg, bold) -> styled ~fg ~bg:raised ~bold text)
           segments)
    ^ styled ~bg:raised (String.make (max 0 (width - visible)) ' ')
  in
  let seg ?(bold = false) text fg = (text, fg, bold) in
  let blank = row [] in
  let fields = view.view_fields in
  let count = List.length fields in
  let title_row =
    if view.view_title = "" then []
    else
      [
        row
          [
            seg "  " muted;
            seg (Tui.truncate (max 1 (width - 4)) view.view_title) muted;
          ];
      ]
  in
  let tabs_row =
    if Form_present.single view then []
    else
      let labels =
        List.map
          (fun field ->
            Tui.truncate 24 (Form_present.field_label field))
          fields
        @ [ "Submit" ]
      in
      let total =
        List.fold_left (fun acc l -> acc + Tui.text_width l + 2) 0 labels
      in
      if total <= width - 8 then
        [
          row
            (seg "  " muted
             :: List.concat
                  (List.mapi
                     (fun i label ->
                       [
                         seg ~bold:(i = view.tab) label
                           (if i = view.tab then base else muted);
                         seg "  " muted;
                       ])
                     labels));
        ]
      else
        [
          row
            [
              seg "  " muted;
              seg
                ((if Form_present.confirm view then "Review"
                  else
                    Printf.sprintf "Field %d of %d" (view.tab + 1) count)
                 ^ Printf.sprintf " \u{00b7} %d/%d completed"
                     (Form_present.answered_count view) count)
                muted;
            ];
        ]
  in
  let body =
    if Form_present.confirm view then
      (* form.tsx review: label muted + ": " + value *)
      List.map
        (fun (field : Form_present.field) ->
          row
            [
              seg "  " muted;
              seg (Tui.truncate 40 (Form_present.field_label field) ^ ": ")
                muted;
              seg (Form_present.display_value view field)
                (if Form_present.answer_of view field.key = None then
                   if field.required then
                     theme.Tui_theme.text_feedback_error.base
                   else muted
                 else base);
            ])
        fields
    else
      match Form_present.current_field view with
      | None -> []
      | Some field ->
          let heading =
            [
              row
                [
                  seg "  " base;
                  seg
                    (Tui.truncate (max 1 (width - 4))
                       (match field.description with
                        | Some description when description <> "" ->
                            description
                        | _ -> Form_present.field_label field))
                    base;
                ];
            ]
          in
          if Form_present.textual field then
            heading @ [ blank ]
            @ [
                row
                  [
                    seg "   " base;
                    seg
                      (if view.text = "" then "Type your answer"
                       else view.text)
                      (if view.text = "" then muted else base);
                  ];
              ]
          else
            let rows = Form_present.rows field in
            let answer = Form_present.answer_of view field.key in
            let picked value =
              match answer with
              | Some (Json.Array values) -> List.mem value values
              | Some other -> other = value
              | None -> false
            in
            let multi = field.type_ = "multiselect" in
            let option_row i label description is_picked =
              let active = i = view.selected in
              let checkbox =
                if multi then
                  [
                    seg
                      (if is_picked then "[\u{2713}] " else "[ ] ")
                      (if active then ff.focused
                       else if is_picked then ff.selected
                       else muted);
                  ]
                else []
              in
              row
                ([
                   seg "  " base;
                   seg (Printf.sprintf "%d. " (i + 1))
                     (if active then ff.focused else muted);
                 ]
                 @ checkbox
                 @ [
                     seg (Tui.truncate (max 1 (width - 12)) label)
                       (if active then ff.focused else ff.base);
                   ]
                 @
                 if (not multi) && is_picked then
                   [ seg " \u{2713}" ff.selected ]
                 else [])
              :: (match description with
                 | Some description when description <> "" ->
                     [
                       row
                         [
                           seg (if multi then "         " else "     ")
                             muted;
                           seg
                             (Tui.truncate (max 1 (width - 14))
                                description)
                             muted;
                         ];
                     ]
                 | _ -> [])
            in
            let option_rows =
              List.mapi
                (fun i (value, label, description) ->
                  option_row i label description (picked value))
                rows
              |> List.concat
            in
            let custom_rows =
              if Form_present.has_custom field then
                option_row (List.length rows)
                  (if view.text = "" then "Type your own answer"
                   else view.text)
                  None
                  (match answer with
                   | Some (Json.String value) ->
                       value = view.text && view.text <> ""
                   | Some (Json.Array values) ->
                       List.mem (Json.String view.text) values
                   | _ -> false)
              else []
            in
            heading @ [ blank ] @ option_rows @ custom_rows
  in
  let footer =
    (* form.tsx footer hints: key in text.base, label muted *)
    let hint key label = [ seg key base; seg (" " ^ label ^ "  ") muted ] in
    let hints =
      (if Form_present.single view then [] else hint "\u{21c6}" "tab")
      @ (if
           (not (Form_present.confirm view))
           && (match Form_present.current_field view with
              | Some field -> not (Form_present.textual field)
              | None -> false)
           && not view.editing
         then hint "\u{2191}\u{2193}" "select"
         else [])
      @ hint "enter" (Form_present.action_label view)
      @ hint "esc" (if view.editing then "close" else "dismiss")
    in
    let left_width =
      List.fold_left (fun acc (t, _, _) -> acc + Tui.text_width t) 2 hints
    in
    let error = view.error in
    let gap =
      max 1 (width - 1 - left_width - Tui.text_width error - 3)
    in
    row
      (seg "  " muted :: hints
       @ [
           seg (String.make gap ' ') muted;
           seg error theme.Tui_theme.text_feedback_error.base;
         ])
  in
  (* form.tsx box gap=1 paddingTop/Bottom=1: blank between title,
     tabs and body sections *)
  let section rows = if rows = [] then [] else rows @ [ blank ] in
  [ blank ] @ section title_row @ section tabs_row @ body
  @ [ blank; footer; blank ]

(* form.tsx mouse geometry, mirroring form_lines row order:
   blank, title?, tabs?, body, blank, footer, blank. The form
   replaces the prompt at the bottom of the session column
   (content_lines_inner bottom + trailing pad row), inside the
   session padding and right of any vertical tab strip. *)
let form_mouse_step state kind ~x ~y =
  match visible_form state with
  | None -> (state, None)
  | Some view ->
      let w = width state and h = height state in
      let layout = layout_of ~width:w state in
      let strip = if layout.tabs_horizontal then 1 else 0 in
      let pad = if layout.content_width < 44 then 1 else 2 in
      let inner = max 1 (layout.content_width - (2 * pad)) in
      let form_len =
        List.length (form_lines ~color:false ~width:inner state view)
      in
      let form_top = strip + (h - strip) - 1 - form_len in
      let row = y - form_top in
      let col = x - layout.tabs_width - pad in
      if row < 0 || row >= form_len || col < 0 || col >= inner then
        (state, None)
      else
        (* form_lines: blank, (title, blank)?, (tabs, blank)?,
           body, blank, footer, blank *)
        let title_rows = if view.view_title = "" then 0 else 2 in
        let tabs_row = 1 + title_rows in
        let has_tabs = not (Form_present.single view) in
        let body_top = tabs_row + if has_tabs then 2 else 0 in
        (* tab labels: row prefix is border + two spaces, each
           label truncated to 24 plus two trailing spaces; the
           compact Field x of N row is not clickable in the
           original either (tabbed() false) *)
        let tab_at () =
          if (not has_tabs) || row <> tabs_row then None
          else
            let labels =
              List.map
                (fun field ->
                  Tui.truncate 24 (Form_present.field_label field))
                view.view_fields
              @ [ "Submit" ]
            in
            let total =
              List.fold_left
                (fun acc l -> acc + Tui.text_width l + 2)
                0 labels
            in
            if total > inner - 8 then None
            else
              let rec go index start = function
                | [] -> None
                | label :: rest ->
                    let stop = start + Tui.text_width label + 2 in
                    if col >= start && col < stop then Some index
                    else go (index + 1) stop rest
              in
              go 0 3 labels
        in
        (* option rows: heading (description, or label when not
           single) then one row per option plus its description
           row, then the custom row *)
        let option_at () =
          if Form_present.confirm view then None
          else
            match Form_present.current_field view with
            | None -> None
            | Some field ->
                if Form_present.textual field then None
                else
                  (* heading row always renders
                     (description ?? label) *)
                  let heading = 2 (* heading + blank *) in
                  let rows = Form_present.rows field in
                  let rec go index at = function
                    | [] ->
                        if
                          Form_present.has_custom field
                          && row = body_top + heading + at
                        then Some (List.length rows)
                        else None
                    | (_, _, description) :: rest ->
                        let span =
                          1
                          + match description with
                            | Some d when d <> "" -> 1
                            | _ -> 0
                        in
                        if
                          row >= body_top + heading + at
                          && row < body_top + heading + at + span
                        then Some index
                        else go (index + 1) (at + span) rest
                  in
                  go 0 0 rows
        in
        let apply view outcome =
          ({ state with form_prompt = Some view }, outcome)
        in
        (match kind with
         | `Drag | `Press `Left -> (
             match option_at () with
             | Some index ->
                 apply (Form_present.select_option view index) None
             | None -> (state, None))
         | `Release -> (
             match tab_at () with
             | Some tab -> apply (Form_present.select_tab view tab) None
             | None -> (
                 match option_at () with
                 | Some index ->
                     let view = Form_present.select_option view index in
                     let view, outcome =
                       Form_present.confirm_option view
                     in
                     apply view outcome
                 | None -> (state, None)))
         | _ -> (state, None))

(* QueuedPromptDock (routes/session/index.tsx): above the
   composer, left border, raised background, "N queued \u{00b7}
   next" truncated to one row, marginBottom 1. Steer pending
   rows render in the transcript instead (UserMessage with
   border.base while delivery is pending). *)
let queued_dock_lines ?color ~width state =
  match queued_for_current state with
  | [] -> []
  | queued ->
      let theme = (tui state).Tui.theme in
      let count = List.length queued in
      let next =
        (snd (List.hd queued)).pending_text
        |> String.map (fun c -> if c = '\n' then ' ' else c)
      in
      let label = Printf.sprintf "%d queued" count in
      let inner = max 1 (width - 1 - 4) in
      let visible =
        Tui.truncate inner (label ^ " \u{00b7} " ^ next)
      in
      let rendered =
        styled ?color state ~fg:theme.Tui_theme.text_base label
        ^ styled ?color state ~fg:theme.Tui_theme.text_muted
            (String.sub visible (String.length label)
               (String.length visible - String.length label))
      in
      let bg = theme.Tui_theme.background_raised_base in
      let border_row =
        styled ?color state ~fg:theme.Tui_theme.border_base "\u{2503}"
        ^ styled ?color state ~bg (String.make (max 0 (width - 1)) ' ')
      in
      [
        border_row;
        styled ?color state ~fg:theme.Tui_theme.border_base "\u{2503}"
        ^ styled ?color state ~bg
            ("  " ^ rendered
            ^ String.make (max 0 (inner - Tui.text_width visible)) ' '
            ^ "  ");
        border_row;
        Tui.pad width "";
      ]

let location_missing_lines ?color ~width state directory =
  let theme = (tui state).Tui.theme in
  let raised = theme.Tui_theme.background_raised_base in
  let actions_bg = Tui_theme.decrease theme raised 1 in
  let row ?(bg = raised) segments =
    let visible =
      List.fold_left (fun acc (t, _) -> acc + Tui.text_width t) 1 segments
    in
    styled ?color state
      ~fg:theme.Tui_theme.background_action_primary.focused ~bg
      "\u{2503}"
    ^ String.concat ""
        (List.map
           (fun (text, fg) -> styled ?color state ~fg ~bg text)
           segments)
    ^ styled ?color state ~bg
        (String.make (max 0 (width - visible)) ' ')
  in
  let base = theme.Tui_theme.text_base in
  let muted = theme.Tui_theme.text_muted in
  let shown =
    Tui_util.truncate_middle
      (Tui_util.abbreviate_home ~home:state.screens.home directory)
      72
  in
  [
    row [];
    row
      [
        ("  ", base);
        ("\u{25b3} ", theme.Tui_theme.text_feedback_warning.base);
        ("Session location unavailable", base);
      ];
    row [];
    row [ ("    ", muted); (Tui.truncate (max 1 (width - 5)) shown, muted) ];
    row [];
    row
      [
        ( "    ",
          base );
        ( Tui.truncate (max 1 (width - 5))
            "Choose another directory to continue this session.",
          base );
      ];
    row [];
    row ~bg:actions_bg
      [
        ("  ", base);
        ("Choose directory", base);
        ( String.make
            (max 1 (width - 2 - 16 - String.length "enter confirm" - 2))
            ' ',
          muted );
        ("enter confirm", muted);
      ];
  ]

let compaction_queued_lines ?color ~width state =
  if not (compaction_queued_visible state) then []
  else
    let theme = (tui state).Tui.theme in
    let label = " \u{25c7} Compaction queued " in
    let label_w = Tui.text_width label in
    let side = max 0 ((width - label_w) / 2) in
    let right = max 0 (width - label_w - side) in
    let rule n =
      String.concat "" (List.init n (fun _ -> "\u{2500}"))
    in
    [
      "";
      styled ?color state ~fg:theme.Tui_theme.border_base (rule side)
      ^ styled ?color state ~fg:theme.Tui_theme.text_muted label
      ^ styled ?color state ~fg:theme.Tui_theme.border_base (rule right);
    ]

let steer_pending_lines ?color ~width state =
  let entries =
    pending_for_current state
    |> List.filter (fun (_, entry) -> entry.pending_delivery = Steer)
  in
  if entries = [] then []
  else
    (* blank row between the streaming text and the pending
       steer block (routes/session pending prompt margin) *)
    Tui.pad width ""
    :: List.concat_map
         (fun (_, entry) ->
         Tui_message.message_lines
           ~color:(Option.value color ~default:(tui state).Tui.color_enabled)
           ~theme:(tui state).Tui.theme ~pending:true ~width
           (Message.user ~id:entry.pending_id
              ~time_created:entry.pending_admitted_at
              ?files:
                (Prompt_attach.files_json entry.pending_files)
              entry.pending_text))
         entries

let content_lines_inner ?color ~width ~height state =
  (* only the permission footer needs the live shell rendering;
     computing it unconditionally rendered the whole transcript
     a second time every frame (long-session frame cost x2) *)
  if false then []
  else
    (* session body is windowed by transcript_offset in the
       else branch below (None = sticky bottom); home does not
       render the transcript at all *)
    (* routes/home.tsx: home prompt is centered, max width 75;
       session prompt spans the content column *)
    let home = is_home state in
    let prompt_width = if home then min width 75 else width in
    let prompt_left = (width - prompt_width + 1) / 2 in
    let center_prompt lines =
      if prompt_width = width then lines
      else
        List.map
          (fun line ->
            String.make prompt_left ' ' ^ line
            ^ String.make (max 0 (width - prompt_left - prompt_width)) ' ')
          lines
    in
    (* prompt unmounted under form/permission/dialog: a stale
       autocomplete must not overlay the transcript *)
    let autocomplete =
      if
        visible_form state <> None
        || awaiting_visible_permission state
        || location_unavailable state <> None
        || state.dialog <> None || state.panel <> None
        || state.connect_view <> None
      then []
      else
        center_prompt (autocomplete_lines ?color ~width:prompt_width state)
    in
    (* composerVisible(): hidden while a permission prompts *)
    let composer =
      if awaiting_visible_permission state then []
      else
        Tui_sidebar.render_composer ?color ~width
          (composer_with_live_jobs state)
    in
    let prompt =
      center_prompt (prompt_lines ?color ~width:prompt_width ~height state)
    in
    (* component/prompt footer row sits directly under the prompt:
       location left, hints right (feature-plugins/prompt/footer) *)
    let prompt_footer =
      let prompt_footer =
      if is_running state then
        (* prompt/index.tsx running footer: spinner + esc
           interrupt left, shortcut hints right; no location *)
        let theme = (tui state).Tui.theme in
        let left_visible =
          if state.live.interrupt_armed_at <> None then
            "         esc again to interrupt"
          else "         esc interrupt"
        in
        let hints =
          if prompt_width >= 44 then "shift+tab agents  ctrl+p commands"
          else ""
        in
        let gap =
          max 1 (prompt_width - String.length left_visible
                 - String.length hints)
        in
        [
              " "
              ^ Tui_message.knight_rider_line
                  ~color:(Option.value color
                            ~default:(tui state).Tui.color_enabled)
                  ~theme ~frame:state.live.frame
                  ~fg:(Tui.agent_color (tui state)) ()
              ^ " "
              ^ Tui_message.interrupt_hint
                  ~color:(Option.value color
                            ~default:(tui state).Tui.color_enabled)
                  ~theme
                  ~armed:(state.live.interrupt_armed_at <> None) ()
              ^ String.make gap ' '
              ^ styled ?color state ~fg:theme.text_muted hints;
        ]
      else
          [ Tui.footer_line ?color ~width:prompt_width (tui state) ]
      in
      let status_inline =
        slot_compose_inline state "prompt.footer.status" []
      in
      let file_inline = slot_compose_inline state "prompt.footer.file" [] in
      let inline =
        String.concat "  "
          (List.filter (fun text -> text <> "")
             [ status_inline; file_inline ])
      in
      let prompt_footer =
        if inline = "" then prompt_footer
        else
          (* prompt/index.tsx footer box is height 1: status and
             file slots share the footer row (flexShrink/truncate),
             never a second row -- an extra row moved the prompt
             bottom border up/down while typing *)
          match prompt_footer with
          | first :: rest ->
              let room =
                max 0 (prompt_width - Tui.text_width inline - 2)
              in
              Tui.truncate prompt_width
                (Tui.truncate room first ^ "  " ^ inline)
              :: rest
          | [] -> [ Tui.truncate prompt_width inline ]
      in
      (* footer.tsx GoalStatus: ◎ goal[/paused|/met] left of
         usage, colored by status; click opens GoalDialog *)
      let prompt_footer =
        match state.goal_view with
        | None -> prompt_footer
        | Some goal ->
            let theme = (tui state).Tui.theme in
            let fg =
              match goal.Tui_screens.goal_status with
              | Tui_screens.Goal_paused ->
                  theme.text_feedback_warning.base
              | Goal_complete -> theme.text_feedback_success.base
              | Goal_active -> theme.text_muted
            in
            let label =
              Tui_screens.goal_footer_label goal.goal_status
            in
            (match prompt_footer with
             | first :: rest ->
                 Tui.truncate prompt_width
                   (styled ?color state ~fg label
                    ^ styled ?color state ~fg:theme.text_muted " · "
                    ^ first)
                 :: rest
             | [] -> [ styled ?color state ~fg label ])
      in
      (* footer.tsx live counts: "↓ 1 shell · 2 scripts" left of
         goal/usage while background work runs; click opens the
         composer on busyTab (session.child.first). *)
      let prompt_footer =
        let shells = List.length (running_shell_jobs state) in
        let scripts = List.length (running_script_jobs state) in
        let session = (tui state).Tui.session in
        let subagents =
          List.length
            (List.filter
               (fun (e : Tui_dialog.session_entry) ->
                 e.parent_id = Some session.Session.id
                 && drive_running e.id)
               state.sessions)
        in
        let live =
          List.filter_map
            (fun (count, noun) -> live_label count noun)
            [ (scripts, "script"); (subagents, "subagent"); (shells, "shell") ]
        in
        match live with
        | [] -> prompt_footer
        | _ ->
            let theme = (tui state).Tui.theme in
            let shortcut =
              match
                Tui_keybind.keys_for state.screens.keybinds
                  "session.child.first"
              with
              | key :: _ -> key ^ " "
              | [] -> ""
            in
            let label =
              styled ?color state ~fg:theme.text_base shortcut
              ^ styled ?color state ~fg:theme.text_muted
                  (String.concat " \u{00b7} " live)
            in
            (match prompt_footer with
             | first :: rest ->
                 Tui.truncate prompt_width
                   (label
                    ^ styled ?color state ~fg:theme.text_muted
                        " \u{00b7} "
                    ^ first)
                 :: rest
             | [] -> [ label ])
      in
      center_prompt (slot_compose state "prompt.footer" prompt_footer)
    in
    if home then
      (* routes/home.tsx: flexGrow spacer, height-3 spacer, logo,
         height-1 spacer, update slot, prompt (paddingTop 1),
         flexGrow spacer, footer. The logo+prompt block is
         vertically centered, not pinned to the bottom. *)
      let logo = Tui.logo_block ?color ~width ~height (tui state) in
      (* UpdateNotification slot: one centered row under the
         logo gap when an update is available/installed and not
         dismissed (routes/home.tsx) *)
      let update_line =
        if state.update_dismissed
           || List.mem "opencode.home" state.plugin_disabled then []
        else
          match
            Tui_screens.update_notification_of_state
              ~remote:state.screens.update_remote
              state.screens.update_state
          with
          | Some notification -> (
              match Tui_feature.update_notification_text notification with
              | Some text ->
                  let text_w = Tui.text_width text in
                  let logo_x = max 0 ((width - 39 + 1) / 2) in
                  let left = logo_x + max 0 ((39 - text_w) / 2) in
                  [ Tui.pad width (String.make left ' ' ^ text) ]
              | None -> [])
          | None -> []
      in
      let block =
        logo @ [ Tui.pad width "" ] @ update_line @ [ Tui.pad width "" ]
        @ composer @ prompt @ prompt_footer
      in
      (* feature-plugins/home/footer: paddingTop/Bottom 1 around
         the version row at the bottom right *)
      let version =
        if state.screens.highlights_version = "" then "2.5.1"
        else state.screens.highlights_version
      in
      let home_footer =
        if height >= 14 && width >= 44 then
          let theme = (tui state).Tui.theme in
          (* feature-plugins/home/footer.tsx: MCP status left,
             version right *)
          let mcp_left =
            if state.mcp_servers = [] then ""
            else
              let failed =
                List.length
                  (List.filter
                     (fun (server : Tui_dialogs.mcp_server) ->
                       server.status = "failed")
                     state.mcp_servers)
              in
              let connected =
                List.length
                  (List.filter
                     (fun (server : Tui_dialogs.mcp_server) ->
                       server.status = "connected")
                     state.mcp_servers)
              in
              let dot_fg =
                if failed > 0 then theme.text_feedback_error.base
                else if connected > 0 then
                  theme.text_feedback_success.base
                else theme.text_muted
              in
              let label =
                if failed > 0 then
                  Printf.sprintf "%d MCP failed" failed
                else Printf.sprintf "%d MCP" connected
              in
              "  "
              ^ styled ?color state ~fg:dot_fg "⊙ "
              ^ styled ?color state ~fg:theme.text_base label
              ^ if width >= 64 then
                  " " ^ styled ?color state ~fg:theme.text_muted "/mcps"
                else ""
          in
          let mcp_visible =
            if state.mcp_servers = [] then ""
            else
              let failed =
                List.length
                  (List.filter
                     (fun (server : Tui_dialogs.mcp_server) ->
                       server.status = "failed")
                     state.mcp_servers)
              in
              let connected =
                List.length
                  (List.filter
                     (fun (server : Tui_dialogs.mcp_server) ->
                       server.status = "connected")
                     state.mcp_servers)
              in
              "  ⊙ "
              ^ (if failed > 0 then
                   Printf.sprintf "%d MCP failed" failed
                 else Printf.sprintf "%d MCP" connected)
              ^ if width >= 64 then " /mcps" else ""
          in
          (* home/footer.tsx Plugins: failed count, /plugins at
             width >= 80, gap 2 after the MCP segment *)
          let plugins_visible =
            if state.plugin_failed = 0 then ""
            else
              Printf.sprintf "⊙ %d plugin%s failed" state.plugin_failed
                (if state.plugin_failed = 1 then "" else "s")
              ^ if width >= 80 then " /plugins" else ""
          in
          let plugins_left =
            if state.plugin_failed = 0 then ""
            else
              (if mcp_visible = "" then "  " else "  ")
              ^ styled ?color state
                  ~fg:theme.text_feedback_error.base "⊙ "
              ^ styled ?color state ~fg:theme.text_base
                  (Printf.sprintf "%d plugin%s failed"
                     state.plugin_failed
                     (if state.plugin_failed = 1 then "" else "s"))
              ^ if width >= 80 then
                  " "
                  ^ styled ?color state ~fg:theme.text_muted "/plugins"
                else ""
          in
          (* home/footer.tsx Slot home.footer.status: after
             MCP/plugins, before the version spacer *)
          let status_visible =
            slot_compose_inline state "home.footer.status" []
          in
          let left_visible =
            mcp_visible
            ^ (if plugins_visible = "" then ""
               else if mcp_visible = "" then "  " ^ plugins_visible
               else "  " ^ plugins_visible)
            ^ if status_visible = "" then ""
              else if mcp_visible = "" && plugins_visible = "" then
                "  " ^ status_visible
              else "  " ^ status_visible
          in
          let version_visible = if width >= 64 then version else "" in
          let gap =
            max 0
              (width - 2 - Tui.text_width left_visible
             - Tui.text_width version_visible)
          in
          Tui.pad width
            (mcp_left ^ plugins_left
            ^ (if status_visible = "" then ""
               else "  " ^ status_visible)
            ^ String.make gap ' '
            ^ styled ?color state ~fg:theme.text_muted version_visible)
        else Tui.pad width ""
      in
      let home_footer_lines =
        slot_compose state "home.footer" [ home_footer ]
        |> List.map (fun line ->
               if line = home_footer then line
               else Tui.pad width ("  " ^ line))
      in
      let slot_lines =
        match List.rev home_footer_lines with
        | _ :: rest -> List.rev rest
        | [] -> []
      in
      let home_footer =
        match List.rev home_footer_lines with
        | last :: _ -> last
        | [] -> Tui.pad width ""
      in
      let avail = max 0 (height - 3 - List.length slot_lines) in
      let slack = max 0 (avail - List.length block) in
      let top = min slack (if slack <= 3 then slack else (slack - 2) / 2 + 3) in
      let bottom_spacer = slack - top in
      let lines =
        List.init top (fun _ -> Tui.pad width "")
        @ block
        @ List.init bottom_spacer (fun _ -> Tui.pad width "")
        @ slot_lines
        @ [ Tui.pad width ""; home_footer; Tui.pad width "" ]
      in
      let lines =
        overlay_autocomplete
          ~prompt_start:
            (top + List.length logo + 2 + List.length update_line
           + List.length composer)
          autocomplete lines
      in
      (* routes/home.tsx: full-screen background.base *)
      let theme = (tui state).Tui.theme in
      List.map
        (fun line ->
          let visible = Tui.text_width line in
          styled ?color state ~bg:theme.background_base line
          ^ styled ?color state ~bg:theme.background_base
              (String.make (max 0 (width - visible)) ' '))
        lines
    else
      let composer_top = slot_compose state "session.composer.top" [] in
      let dock = queued_dock_lines ?color ~width state in
      let dock =
        (* BackgroundToolHint: after 3s of a blocking shell/
           execute, muted hint above the composer. *)
        match
          Background_jobs.blocking_hint
            (tui state).Tui.session.Session.id
        with
        | None -> dock
        | Some _ ->
            let theme = (tui state).Tui.theme in
            let shortcut =
              match
                Tui_keybind.keys_for state.screens.keybinds "session.background"
              with
              | key :: _ -> Some key
              | [] -> None
            in
            (match shortcut with
             | None -> dock
             | Some shortcut ->
                 [
                   Tui.pad width "";
                   "   "
                   ^ styled ?color state ~fg:theme.Tui_theme.text_muted
                       "Press "
                   ^ styled ?color state ~fg:theme.Tui_theme.text_base
                       shortcut
                   ^ styled ?color state ~fg:theme.Tui_theme.text_muted
                       " to move running work to the background";
                 ]
                 @ dock)
      in
      let bottom =
        if awaiting_visible_permission state then
          List.map (Tui.pad width) composer_top
          @ composer
          @ Tui_live.permission_lines ?color ~diff_view:(diff_view_setting state)
            ~diff_wrap:(diff_wrap_of_setting state) ~width state.live
          @ [ Tui.pad width "" ]
        else if visible_form state <> None then
          List.map (Tui.pad width) composer_top
          @ composer
          @ form_lines ?color ~width state
              (Option.get (visible_form state))
          @ [ Tui.pad width "" ]
        else if location_unavailable state <> None then
          List.map (Tui.pad width) composer_top
          @ dock @ composer
          @ location_missing_lines ?color ~width state
              (Option.get (location_unavailable state))
          @ [ Tui.pad width "" ]
        else
          List.map (Tui.pad width) composer_top
          @ dock @ composer @ prompt @ prompt_footer
          @ [ Tui.pad width "" ]
      in
      let body_height = max 0 (height - List.length bottom) in
      let body =
        Tui_live.transcript_body_window ?color
          ?copied_id:(Option.map fst state.copy_icon_copied)
          ~diff_view:(diff_view_of_setting state)
          ~diff_wrap:(diff_wrap_of_setting state)
          ~pending_lines:
            (compaction_queued_lines ?color ~width state
             @ steer_pending_lines ?color ~width state)
          ~width ~height:body_height ~offset:state.transcript_offset
          state.live
      in
      overlay_autocomplete
        ~prompt_start:
          (body_height + List.length composer_top
         + List.length composer)
        autocomplete (body @ bottom)


(* routes/session/index.tsx: session column paddingLeft/Right
   2 (1 under width 44); home keeps its centered layout *)
let content_lines ?color ~width ~height state =
  if is_home state then content_lines_inner ?color ~width ~height state
  else
    let pad = if width < 44 then 1 else 2 in
    let inner = max 1 (width - (2 * pad)) in
    content_lines_inner ?color ~width:inner ~height state
    |> List.map (fun line ->
           String.make pad ' ' ^ line ^ String.make pad ' ')

(* --- feature-plugin panel rendering --- *)

let pad_line width line =
  let line = Tui.truncate width line in
  line ^ String.make (max 0 (width - Tui.text_width line)) ' '

let diff_visible_files state =
  let files = state.screens.diff_files in
  let tree = Tui_feature.build_file_tree files in
  let rows =
    Tui_feature.flatten_file_tree ~expanded:state.diff_expanded tree
  in
  let ordered = Tui_feature.ordered_patch_file_indexes rows in
  if not state.diff_single then ordered
  else
    match
      (match state.diff_selected with
       | Some index -> Some index
       | None -> List.nth_opt ordered 0)
    with
    | Some index -> [ index ]
    | None -> []

(* Retained across Review panel toggles/frames: recomputing the
   whole diff body every frame made open/close spike on large
   diffs (2.6.1 #72027 class). Keyed by physical identity of the
   file list plus the visible/reviewed selections and the
   render parameters (width/view/theme). *)
let diff_body_cache :
    (Tui_feature.diff_file list * int list * string list * int * string
     * bool * Tui_theme.t
     * (string list * (int * int) list * (int * int * int) list))
    option
    ref =
  ref None

(* diff-viewer.tsx body: per visible file a header row, then
   PatchDiff (line numbers, added/removed/context backgrounds,
   split only for modified files when the patch pane is at
   least MIN_SPLIT_WIDTH=100, unified for added/deleted). *)
let diff_body ~width state =
  let files = state.screens.diff_files in
  let visible = diff_visible_files state in
  let reviewed = state.diff_reviewed in
  let tui = tui state in
  match !diff_body_cache with
  | Some
      ( cached_files,
        cached_visible,
        cached_reviewed,
        cached_width,
        cached_view,
        cached_color,
        cached_theme,
        body )
    when cached_files == files && cached_visible = visible
         && cached_reviewed = reviewed && cached_width = width
         && cached_view = state.diff_view ^ "/" ^ diff_wrap_setting state
         && cached_color = tui.Tui.color_enabled
         && cached_theme == tui.Tui.theme ->
      body
  | _ ->
      let show_tree =
        Tui_feature.show_file_tree state.diff_tree (List.length files)
        && not (Tui_feature.diff_compact width)
      in
      let tree_width =
        if show_tree then max 30 (min 40 (width / 4)) else 0
      in
      let pane = max 1 (width - tree_width) in
      let lines = ref [] in
      let line_count = ref 0 in
      let file_anchors = ref [] in
      let hunk_anchors = ref [] in
      let push line =
        lines := line :: !lines;
        incr line_count
      in
      List.iter
        (fun file_index ->
          match List.nth_opt files file_index with
          | None -> ()
          | Some file ->
              file_anchors := (file_index, !line_count) :: !file_anchors;
              push
                (Printf.sprintf "%s%s  +%d -%d"
                   (if List.mem file.file reviewed then "✓ " else "")
                   file.file file.additions file.deletions);
              let view =
                if file.status <> "modified" then Tui_message.Unified
                else if state.diff_view = "split" && pane >= 100 then
                  Tui_message.Split
                else Tui_message.Unified
              in
              let rendered =
                Tui_message.diff_lines ~color:tui.Tui.color_enabled
                  ~theme:tui.Tui.theme ~view
                  ~wrap:(diff_wrap_of_setting state) ~width:pane file.patch
              in
              let plain =
                Tui_message.diff_lines ~color:false ~view
                  ~wrap:(diff_wrap_of_setting state) ~width:pane file.patch
              in
              let hunk_index = ref 0 in
              List.iter2
                (fun styled plain_line ->
                  if
                    String.length plain_line >= 4
                    && String.sub plain_line 0 4 = " @@ "
                  then begin
                    hunk_anchors :=
                      (file_index, !hunk_index, !line_count)
                      :: !hunk_anchors;
                    incr hunk_index
                  end;
                  push styled)
                rendered plain;
              push "")
        visible;
      let body =
        (List.rev !lines, List.rev !file_anchors, List.rev !hunk_anchors)
      in
      (* Retain only bounded bodies: a huge diff (generated
         files) otherwise pins tens of MB for the whole session
         after the panel closes. Past 8MB recompute per open. *)
      let body_lines, _, _ = body in
      let body_bytes =
        List.fold_left
          (fun acc line -> acc + String.length line + 32)
          0 body_lines
      in
      diff_body_cache :=
        (if body_bytes <= 8 * 1024 * 1024 then
           Some
             ( files,
               visible,
               reviewed,
               width,
               state.diff_view ^ "/" ^ diff_wrap_setting state,
               tui.Tui.color_enabled,
               tui.Tui.theme,
               body )
         else None);
      body

(* DiffViewerHelpDialog: grouped Review/Scroll/View rows,
   shortcut column width 17 + gap 2, unbound when no binding. *)
let diff_help_lines ~width ~height state =
  let shortcut row =
    match row.Tui_feature.help_literal with
    | Some literal -> literal
    | None ->
        let parts =
          if row.help_all_bindings then
            List.concat_map
              (Tui_keybind.keys_for state.screens.keybinds)
              row.help_ids
          else
            List.filter_map
              (fun id ->
                match Tui_keybind.keys_for state.screens.keybinds id with
                | key :: _ -> Some key
                | [] -> None)
              row.help_ids
        in
        if parts = [] then "unbound" else String.concat " / " parts
  in
  let compact = Tui_feature.diff_compact width in
  let groups =
    Tui_feature.diff_help_groups ~single:state.diff_single
      ~tree:(not compact) ~fullscreen:true
  in
  let body =
    List.concat_map
      (fun (title, rows) ->
        title
        :: List.map
             (fun row ->
               let keys = shortcut row in
               keys
               ^ String.make (max 2 (19 - Tui.text_width keys)) ' '
               ^ row.help_label)
             rows
        @ [ "" ])
      groups
  in
  let body =
    match List.rev body with "" :: rest -> List.rev rest | _ -> body
  in
  let shown =
    Tui_feature.diff_help_height ~terminal_height:height groups
  in
  let body = List.filteri (fun i _ -> i < shown) body in
  ("Diff shortcuts  esc close" :: "" :: body)
  |> List.map (pad_line width)
  |> fun lines ->
  lines
  @ List.init (max 0 (height - List.length lines)) (fun _ ->
        pad_line width "")

let diff_panel_lines ~width ~height state =
  let files = state.screens.diff_files in
  if state.diff_help then diff_help_lines ~width ~height state
  else
    let mode = state.screens.diff_source in
    let detail = state.screens.diff_source_detail in
    let loading = state.screens.diff_loading in
    let compact = Tui_feature.diff_compact width in
    let show_tree =
      (not compact)
      && Tui_feature.show_file_tree state.diff_tree (List.length files)
    in
    let reviewed_count =
      List.length
        (List.filter
           (fun (f : Tui_feature.diff_file) ->
             List.mem f.file state.diff_reviewed)
           files)
    in
    let count =
      Printf.sprintf "%d/%d" reviewed_count (List.length files)
    in
    (* source header: label + detail left, reviewed/total right;
       with the file tree it sits over the tree column instead *)
    let header_for header_width =
      let left =
        "  "
        ^ Tui_feature.diff_source_label mode
        ^ (match
             Tui_feature.diff_source_detail ~loading ~mode ~detail
           with
           | Some detail -> " · " ^ detail
           | None -> "")
      in
      let right =
        if show_tree then count
        else if compact then count ^ " "
        else count ^ " ?"
      in
      let gap =
        max 1
          (header_width - Tui.text_width left - Tui.text_width right)
      in
      pad_line header_width (left ^ String.make gap ' ' ^ right)
    in
    (* compact footer: close shortcut left, help see-all right *)
    let footer =
      if not compact then []
      else
        let first id =
          match Tui_keybind.keys_for state.screens.keybinds id with
          | key :: _ -> key
          | [] -> ""
        in
        let left = "  " ^ first "diff.close" ^ " close" in
        let right = first "diff.help" ^ " see all " in
        let gap =
          max 1 (width - Tui.text_width left - Tui.text_width right)
        in
        [ pad_line width (left ^ String.make gap ' ' ^ right) ]
    in
    let body_state =
      Tui_feature.diff_body_state ~loading ~mode ~detail
        ~file_count:(List.length files)
    in
    match Tui_feature.diff_body_state_text body_state with
    | Some text ->
        (* loading/error/unavailable/empty: padded text under the
           header, compact footer still pinned at the bottom *)
        let lines =
          header_for width :: "" :: ("  " ^ text)
          :: List.init
               (max 0 (height - 3 - List.length footer))
               (fun _ -> pad_line width "")
        in
        List.map (pad_line width) lines @ footer
    | None ->
        let tree_width =
          if show_tree then max 30 (min 40 (width / 4)) else 0
        in
        let body, _, _ = diff_body ~width state in
        let tree_lines =
          if not show_tree then []
          else
            let tree = Tui_feature.build_file_tree files in
            Tui_feature.flatten_file_tree
              ~expanded:state.diff_expanded tree
            |> List.map (fun (row : Tui_feature.tree_row) ->
                   let indent = String.make (row.row_depth * 2) ' ' in
                   match row.row_kind with
                   | `Directory ->
                       indent
                       ^ (if List.mem row.row_id state.diff_expanded
                          then "▾ "
                          else "▸ ")
                       ^ row.row_name
                   | `File ->
                       let selected =
                         row.row_file_index = state.diff_selected
                       in
                       let counts =
                         match row.row_file_index with
                         | Some index -> (
                             match List.nth_opt files index with
                             | Some file ->
                                 Printf.sprintf " +%d -%d"
                                   file.additions file.deletions
                             | None -> "")
                         | None -> ""
                       in
                       (if selected then "┃ " else "  ")
                       ^ indent ^ row.row_name ^ counts)
        in
        let view_height =
          max 1 (height - 1 - List.length footer)
        in
        let max_scroll = max 0 (List.length body - view_height) in
        let scroll = max 0 (min state.diff_scroll max_scroll) in
        let body_window =
          body
          |> List.filteri (fun i _ ->
                 i >= scroll && i < scroll + view_height)
        in
        let body_width = width - tree_width in
        let header =
          if show_tree then
            pad_line tree_width (header_for tree_width)
            ^ pad_line body_width ""
          else header_for width
        in
        header
        :: List.init view_height (fun i ->
               let tree_part =
                 if show_tree then
                   pad_line tree_width
                     (Option.value (List.nth_opt tree_lines i)
                        ~default:"")
                 else ""
               in
               tree_part
               ^ pad_line body_width
                   (Option.value (List.nth_opt body_window i)
                      ~default:""))
        @ footer

let plugins_panel_lines ~width ~height state =
  match state.plugin_detail with
  | Some entry ->
      [
        Printf.sprintf "%s plugin error"
          (match entry.runtime with `Tui -> "TUI" | `Server -> "Server");
        "";
        "Plugin: " ^ Tui_feature.plugin_label entry;
        "Status: failed";
        "Runtime: "
        ^ (match entry.runtime with `Tui -> "tui" | `Server -> "server");
        "Source: " ^ entry.target;
        "";
        Option.value entry.error ~default:"Unknown plugin error";
        "";
        "esc back";
      ]
      |> List.map (pad_line width)
      |> fun lines ->
      lines
      @ List.init (max 0 (height - List.length lines)) (fun _ ->
            pad_line width "")
  | None ->
      let entries = visible_plugin_entries state in
      let selected =
        max 0 (min state.plugin_selected (max 0 (List.length entries - 1)))
      in
      let rows = ref [] in
      let category = ref None in
      List.iteri
        (fun i (entry : Tui_feature.plugin_entry) ->
          let cat =
            match entry.runtime with `Tui -> "TUI" | `Server -> "Server"
          in
          if !category <> Some cat then begin
            category := Some cat;
            rows := cat :: !rows
          end;
          let footer =
            if entry.updating then "updating"
            else Option.value (Tui_feature.plugin_footer entry) ~default:""
          in
          let gutter =
            if entry.status = "failed" then "x " else "  "
          in
          rows :=
            Printf.sprintf "%s%s%s%s"
              (if i = selected then "┃ " else "  ")
              gutter
              (Tui_feature.plugin_label entry)
              (if footer = "" then "" else "  " ^ footer)
            :: !rows)
        entries;
      let body = List.rev !rows in
      let focused = List.nth_opt entries selected in
      let hints =
        (match focused with
         | Some entry when entry.error <> None && entry.runtime <> `Tui ->
             "enter view error  "
         | _ -> "")
        ^ Printf.sprintf "ctrl+a %s internal"
            (if state.plugin_show_internal then "hide" else "show")
        ^ (match focused with
           | Some entry when Tui_feature.plugin_updatable entry ->
               "  ctrl+u update"
           | _ -> "")
        ^ if
            List.exists
              (fun (e : Tui_feature.plugin_entry) ->
                e.runtime = `Server && e.package_target <> None)
              (plugin_entries state)
          then
            "  ctrl+r "
            ^ if state.plugin_checking then "checking for updates"
              else "check for updates"
          else ""
      in
      let lines =
        "Plugins" :: ""
        :: (if entries = [] then [ "No plugins installed" ] else body)
        @ [ ""; hints ]
      in
      lines
      |> List.map (pad_line width)
      |> fun lines ->
      let lines =
        if List.length lines > height then
          List.filteri (fun i _ -> i < height) lines
        else lines
      in
      lines
      @ List.init (max 0 (height - List.length lines)) (fun _ ->
            pad_line width "")

let stats_panel_lines ~width ~height state =
  let lines =
    match state.screens.stats_input with
    | Some stats ->
        let logo_lines =
          List.mapi
            (fun index _ ->
              Tui.logo_line ~color:false ~width (tui state) index)
            Tui.logo_left
        in
        Tui_feature.stats_poster_lines ~terminal_width:width
          ~terminal_height:height ~logo_lines stats
    | None ->
        if state.screens.stats_lines <> [] then state.screens.stats_lines
        else if state.usage_lines <> [] then state.usage_lines
        else [ "opencode / stats"; ""; "Gathering your stats…" ]
  in
  let max_scroll = max 0 (List.length lines - height) in
  let scroll = max 0 (min state.screen_scroll max_scroll) in
  let window =
    List.filteri (fun i _ -> i >= scroll && i < scroll + height) lines
  in
  List.map (pad_line width) window
  @ List.init (max 0 (height - List.length window)) (fun _ ->
        pad_line width "")

let terminal_panel_lines ~width ~height state =
  let entries =
    state.terminal_entries
    |> List.mapi (fun i (_, title) ->
           (if i = state.screen_scroll then "┃ " else "  ") ^ title)
  in
  let new_marker =
    if state.screen_scroll >= List.length state.terminal_entries then "┃ "
    else "  "
  in
  let lines =
    "Terminals" :: "" :: entries
    @ [ new_marker ^ "+ New terminal"; ""; "enter select  esc back" ]
  in
  List.map (pad_line width) lines
  @ List.init (max 0 (height - List.length lines)) (fun _ ->
        pad_line width "")

let terminal_pane_lines ~width ~height state =
  let title =
    if state.terminal_title = "" then "Terminal" else state.terminal_title
  in
  let body =
    match state.terminal_failure with
    | Some failure -> [ failure ]
    | None -> (
        match state.terminal_screen with
        | Some screen ->
            let palette, fg, bg =
              match Tui_feature.vt_palette screen with
              | Some palette -> palette
              | None -> Tui_theme.terminal_palette (tui state).Tui.theme
            in
            Tui_feature.vt_styled_lines_palette palette fg bg screen
        | None -> [])
  in
  let lines = ("┃ " ^ title) :: List.map (fun line -> " " ^ line) body in
  let lines =
    if List.length lines > height then
      List.filteri (fun i _ -> i < height) lines
    else lines
  in
  List.map (pad_line width) lines
  @ List.init (max 0 (height - List.length lines)) (fun _ ->
        pad_line width "")

let fork_pending_lines ~width ~height _state =
  let lines = [ "Fork session"; ""; "Forking session…" ] in
  List.map (pad_line width) lines
  @ List.init (max 0 (height - List.length lines)) (fun _ ->
        pad_line width "")

(* context/session-tabs.tsx status(): busy while the session
   (or a background drive for it) runs, attention "permission"
   while its permission ask is pending, else "question" while
   its form is pending. Tabs carry no live status of their own,
   so overlay it at render time. *)
let tabs_with_status state (tabs_state : Tui_sidebar.tabs_state) =
  let current = (tui state).Tui.session.Session.id in
  {
    tabs_state with
    Tui_sidebar.tabs =
      List.map
        (fun (tab : Tui_sidebar.tab) ->
          let busy =
            (tab.session_id = current && is_running state)
            || drive_running tab.session_id
          in
          let attention =
            if
              state.permission_owner = Some tab.session_id
              && state.live.Tui_live.permission <> None
            then Some Tui_sidebar.Attention_permission
            else if
              state.form_owner = Some tab.session_id
              && state.form_prompt <> None
            then Some Tui_sidebar.Attention_question
            else None
          in
          { tab with Tui_sidebar.busy; attention })
        tabs_state.Tui_sidebar.tabs;
  }

let render_lines_base ?color ~width ~height state =
  let width, height = Tui_util.clamp_terminal_size width height in
  (* A frame is exactly the terminal height: panel/dialog
     renderers that hand back more rows than the screen (long
     diff/plugin lists) are windowed here, so image_of_lines
     never maps over an unbounded list. *)
  Tui_util.take_tail height
    (if state.fork_pending then fork_pending_lines ~width ~height state
  else if state.terminal_active && state.panel = None && state.dialog = None
  then terminal_pane_lines ~width ~height state
  else
  match state.panel with
  | Some (Diff, _) ->
      (* z-order: diff viewer 2500 < toast 2600 < dialog 3000
         (ui/toast.tsx); dialog panels below keep toast hidden *)
      Tui_screens.overlay_toast ~theme:(tui state).Tui.theme
        ~color_enabled:(tui state).Tui.color_enabled ~width
        state.toast_queue (diff_panel_lines ~width ~height state)
  | Some (Plugins, _) -> plugins_panel_lines ~width ~height state
  | Some (Stats, _) -> stats_panel_lines ~width ~height state
  | Some (Terminal, _) ->
      Tui_screens.overlay_toast ~theme:(tui state).Tui.theme
        ~color_enabled:(tui state).Tui.color_enabled ~width
        state.toast_queue (terminal_panel_lines ~width ~height state)
  | Some (_, panel) -> Tui_dialogs.render_panel_lines ~width ~height panel
  | None -> (
  match state.dialog with
  | Some (_, dialog) -> Tui_dialog.render_lines ?color ~width ~height dialog
  | None ->
      let layout = layout_of ~width state in
      let strip = if layout.tabs_horizontal then 1 else 0 in
      let body_height = max 1 (height - strip) in
      let tabs_lines =
        if layout.tabs_width = 0 then List.init body_height (fun _ -> "")
        else
          Tui_sidebar.render_tabs ?color ~frame:state.live.frame
            ?hovered:
              (match state.tab_dragging with
               | Some _ as dragging -> dragging
               | None -> state.tab_hovered)
            ~width:layout.tabs_width ~height:body_height
            (tabs_with_status state
               (match state.tab_preview with
             | Some (session_id, index) ->
                 {
                   state.tabs with
                   Tui_sidebar.tabs =
                     Tui_sidebar.move_tab state.tabs.Tui_sidebar.tabs
                       session_id index;
                 }
             | None -> state.tabs))
      in
      let content =
        content_lines ?color ~width:layout.content_width ~height:body_height
          state
      in
      let sidebar_lines =
        if layout.sidebar_width = 0 then
          List.init body_height (fun _ -> "")
        else if state.screens.plugin_panel <> None && not (is_home state)
        then
          (* component/panel-host.tsx: session.panel slot fills
             the right pane on raised base (fullscreen: base) *)
          let presentation =
            match state.screens.plugin_panel with
            | Some (_, _, presentation) -> presentation
            | None -> "panel"
          in
          let theme = (tui state).Tui.theme in
          let bg =
            if
              presentation = "fullscreen"
              || layout.content_width <= 1
            then theme.background_base
            else theme.background_raised_base
          in
          let claims = slot_compose state "session.panel" [] in
          List.init body_height (fun i ->
              let line =
                Option.value (List.nth_opt claims i) ~default:""
              in
              let line = pad_line layout.sidebar_width line in
              styled ?color state ~bg line)
        else
          let lines =
            Tui_sidebar.render_sidebar ?color
              ~width:layout.sidebar_width ~height:body_height
              state.sidebar
          in
          (* sidebar.content children are the built-in sections;
             a replace claim takes them over, additive claims
             compose around them, sidebar.footer composes at the
             bottom. Claim rows keep their composed position; the
             host sections window to the remaining height. *)
          let footer_lines = slot_compose state "sidebar.footer" [] in
          let composed =
            slot_compose state "sidebar.content" lines @ footer_lines
          in
          if composed = lines then lines
          else
            let claim_rows =
              List.length composed - List.length lines
            in
            let keep = max 0 (body_height - max 0 claim_rows) in
            let host_seen = ref 0 in
            composed
            |> List.filter (fun line ->
                   if List.mem line lines then begin
                     incr host_seen;
                     !host_seen <= keep
                   end
                   else true)
            |> List.map (fun line ->
                   if List.mem line lines then line
                   else pad_line layout.sidebar_width (" " ^ line))
      in
      let body =
        List.init body_height (fun i ->
            let nth_or_empty lines =
              Option.value (List.nth_opt lines i) ~default:""
            in
            pad_line layout.tabs_width (nth_or_empty tabs_lines)
            ^ pad_line layout.content_width (nth_or_empty content)
            ^ pad_line layout.sidebar_width (nth_or_empty sidebar_lines))
      in
      let lines =
        if strip = 1 then
          Tui_sidebar.render_tabs_horizontal ?color
            ~frame:state.live.frame ?hovered:
              (match state.tab_dragging with
               | Some _ as dragging -> dragging
               | None -> state.tab_hovered)
            ~marquee_offset:state.tab_marquee_offset ~width
            (tabs_with_status state
               (match state.tab_preview with
             | Some (session_id, index) ->
                 {
                   state.tabs with
                   Tui_sidebar.tabs =
                     Tui_sidebar.move_tab state.tabs.Tui_sidebar.tabs
                       session_id index;
                 }
             | None -> state.tabs))
          :: body
        else body
      in
      let lines =
        let composed = slot_compose state "app" lines in
        if composed = lines then lines
        else
          let claim_rows = List.length composed - List.length lines in
          if claim_rows >= 0 then
            (* additive app claims: keep every claim row, trim the
               host frame from the bottom *)
            let keep = max 0 (height - claim_rows) in
            let host_seen = ref 0 in
            composed
            |> List.filter (fun line ->
                   if List.mem line lines then begin
                     incr host_seen;
                     !host_seen <= keep
                   end
                   else true)
            |> List.map (fun line ->
                   if List.mem line lines then line
                   else pad_line width line)
          else
            (* replace takeover of the whole app boundary *)
            List.map (pad_line width) composed
      in
      let lines =
        Tui_screens.overlay_toast ~theme:(tui state).Tui.theme
          ~color_enabled:(tui state).Tui.color_enabled ~width
          state.toast_queue lines
      in
      let lines =
        if not !console_open then lines
        else
          let theme = (tui state).Tui.theme in
          let enabled =
            Option.value color
              ~default:(tui state).Tui.color_enabled
          in
          let rows = max 1 (min (height / 3) (List.length lines)) in
          let shown =
            let all = "Console" :: !console_lines in
            let excess = List.length all - rows in
            if excess <= 0 then all
            else
              let rec drop n = function
                | [] -> []
                | _ :: rest when n > 0 -> drop (n - 1) rest
                | kept -> kept
              in
              drop excess all
          in
          let overlay =
            List.map
              (fun line ->
                Tui_theme.style ~enabled
                  ~fg:theme.Tui_theme.text_muted
                  ~bg:theme.Tui_theme.background_raised_base
                  (pad_line width line))
              shown
          in
          let keep = max 0 (List.length lines - List.length overlay) in
          let rec take n = function
            | [] -> []
            | _ when n <= 0 -> []
            | line :: rest -> line :: take (n - 1) rest
          in
          take keep lines @ overlay
      in
      if not !debug_fps_enabled then lines
      else
        match lines with
        | [] -> lines
        | first :: rest ->
            let fps, frame_ms = !debug_fps_stats in
            let label =
              Printf.sprintf " %.1f fps %.1fms " fps frame_ms
            in
            let label_w = Tui.text_width label in
            if width <= label_w then lines
            else
              let theme = (tui state).Tui.theme in
              let styled_label =
                Tui_theme.style
                  ~enabled:
                    (Option.value color
                       ~default:(tui state).Tui.color_enabled)
                  ~fg:theme.Tui_theme.text_feedback_warning.base
                  ~bg:theme.Tui_theme.background_raised_base label
              in
              (Tui.pad (width - label_w) first ^ styled_label) :: rest))

let overlay_tab_menu ?color ~width ~height:_ state lines =
  match tab_menu_geometry state with
  | None -> lines
  | Some (left, top, menu_width, menu_height, actions, selected) ->
      let theme = (tui state).Tui.theme in
      lines
      |> List.mapi (fun i line ->
             let index = i - top in
             if index < 0 || index >= menu_height then line
             else
               match List.nth_opt actions index with
               | None -> line
               | Some action ->
                   let bg =
                     if action.menu_run && selected = Some index then
                       theme.Tui_theme.background_raised_high
                     else theme.Tui_theme.background_raised_base
                   in
                   let fg =
                     if action.menu_run then theme.Tui_theme.text_base
                     else theme.Tui_theme.text_muted
                   in
                   let text =
                     Tui.truncate (max 1 (menu_width - 2))
                       action.menu_title
                   in
                   let menu_line =
                     styled ?color state ~fg ~bg
                       (" " ^ text
                       ^ String.make
                           (max 0 (menu_width - 1 - Tui.text_width text))
                           ' ')
                   in
                   let plain = Tui.truncate left line in
                   let plain =
                     plain
                     ^ String.make (max 0 (left - Tui.text_width plain)) ' '
                   in
                   plain ^ menu_line
                   ^ styled ?color state
                       (String.make
                          (max 0 (width - left - menu_width))
                          ' '))

let render_lines ?color ~width ~height state =
  let lines =
    overlay_tab_menu ?color ~width ~height state
      (render_lines_base ?color ~width ~height state)
  in
  if color = Some false then lines
  else
    let layout = layout_of ~width state in
    let clip_lo, clip_hi =
      match state.sel_clip with
      | Some clip -> clip
      | None ->
          ( layout.tabs_width,
            layout.tabs_width + layout.content_width )
    in
    apply_selection_highlight ~clip_lo ~clip_hi state lines

(* Copy text for a selection. After edge autoscroll the anchor
   row can sit off-viewport (negative / past the screen): the
   original selection is over renderable content, so copy
   includes the scrolled-off part. Reconstruct it by rendering
   the transcript at each offset covering the selected content
   rows and stitching the viewport slices. On-screen selections
   (including diff/dialog surfaces) read the current frame. *)
let selection_copy_text state selection =
  let w = width state and h = height state in
  let layout = layout_of ~width:w state in
  let clip_lo, clip_hi =
    match state.sel_clip with
    | Some clip -> clip
    | None ->
        (layout.tabs_width, layout.tabs_width + layout.content_width)
  in
  let (x1, y1), (x2, y2) = selection_bounds selection in
  if
    state.dialog <> None || state.panel <> None
    || (y1 >= 0 && y2 < h)
  then
    selection_text ~clip_lo ~clip_hi
      (render_lines ~color:false ~width:w ~height:h state)
      selection
  else
    let total, view, _, offset = transcript_metrics state in
    let strip = if layout.tabs_horizontal then 1 else 0 in
    let row_of y = max 0 (min (total - 1) (offset + y - strip)) in
    let r1 = row_of y1 and r2 = row_of y2 in
    let rows = Array.make (r2 - r1 + 1) "" in
    let rec stitch chunk =
      if chunk <= r2 then begin
        let shifted = set_transcript_offset state chunk in
        let _, _, _, actual = transcript_metrics shifted in
        let lines =
          render_lines ~color:false ~width:w ~height:h shifted
        in
        for i = 0 to view - 1 do
          let row = actual + i in
          if row >= r1 && row <= r2 then
            match List.nth_opt lines (strip + i) with
            | Some line -> rows.(row - r1) <- line
            | None -> ()
        done;
        stitch (chunk + view)
      end
    in
    stitch r1;
    selection_text ~clip_lo ~clip_hi (Array.to_list rows)
      ((x1, 0), (x2, r2 - r1))

(* Cell-exact notty image: every panel and select dialog renders
   through Tui_pixel (dialog columns, button row, toast box,
   halfblock image, help/status/debug/usage/highlights/shell/error
   panels, DialogSelect list, DialogPrompt rename) over the
   line-rendered base. *)
(* Connect subview image (dialog-integration.tsx). *)
let feature_panel_lines state kind =
  let width = width state and height = height state in
  let theme = (tui state).Tui.theme in
  let nd = new_designs state in
  let image =
    match kind with
    | Go_upsell ->
        Tui_pixel.go_upsell_image ~theme ~width ~height
          ~selected:state.go_selected ?reset:state.go_reset ~elapsed_ms:(float_of_int state.live.frame *. 40.)
              ~animate:
                (match
                   state.settings_stored
                     (List.find
                        (fun (setting : Tui_dialogs.setting) ->
                          setting.path = [ "animations" ])
                        Tui_dialogs.settings)
                 with
                | Some (Tui_dialogs.SBool value) -> value
                | _ -> true) ()
    | Go_upsell_connect ->
        Tui_pixel.go_upsell_connect_image ~new_designs:nd ~theme
          ~width ~height ?attempt:state.go_attempt
          ~title:state.go_connect_title ()
    | Btw ->
        Tui_pixel.btw_image ~new_designs:nd ~theme ~width ~height
          ~offset:state.screen_scroll ~copied:state.btw_copied
          ~question:state.btw_question ~answer:state.btw_answer ()
    | Goal_panel -> (
        match state.goal_view with
        | Some goal ->
            Tui_pixel.goal_image ~new_designs:nd ~theme ~width ~height
              ~offset:state.screen_scroll goal
        | None -> Notty.I.empty)
    | Execute_panel -> (
        match state.execute_view with
        | Some view ->
            Tui_pixel.execute_image ~new_designs:nd ~theme ~width
              ~height ~offset:state.screen_scroll
              ~copied:state.execute_copied view
        | None -> Notty.I.empty)
    | Alert ->
        Tui_pixel.alert_image ~new_designs:nd ~theme ~width ~height
          ~title:state.alert_title ~message:state.alert_message ()
    | Export_options ->
        Tui_pixel.export_options_image ~new_designs:nd ~theme ~width
          ~height state.export_options
    | Export_result ->
        Tui_pixel.export_result_image ~new_designs:nd ~theme ~width
          ~height ~copied:state.export_copied ~path:state.export_path
          ()
    | Workspace_changes ->
        Tui_pixel.workspace_file_changes_image ~new_designs:nd ~theme
          ~width ~height ?title:state.workspace_changes_title
          ?message:state.workspace_changes_message
          ~confirm:state.workspace_changes_confirm
          ~active:state.workspace_changes_active
          ~offset:state.screen_scroll state.workspace_changes
    | _ -> Notty.I.empty
  in
  Tui_notty.render_to_string ~width ~height image
  |> String.split_on_char '\n'

(* first occurrence of [label] covering cell (x, y) *)
let label_at lines label ~x ~y =
  match (if y < 0 then None else List.nth_opt lines y) with
  | None -> false
  | Some line ->
      let n = String.length line and m = String.length label in
      let rec search i =
        if i + m > n then false
        else if String.sub line i m = label then
          let col = Tui.text_width (String.sub line 0 i) in
          if x >= col && x < col + Tui.text_width label then true
          else search (i + 1)
        else search (i + 1)
      in
      search 0


(* Copy glyph click (user request): the glyph sits at the end
   of an assistant footer row. A plain click on its cell copies
   that message's text (same text shape as messages.copy) and
   flips the glyph to a check for a few seconds. Drags keep
   selection semantics: this only runs on plain_click. *)
let copy_icon_hit state ~x ~y =
  if is_home state then None
  else
    let w = width state and h = height state in
    let lines = render_lines ~color:false ~width:w ~height:h state in
    match List.nth_opt lines y with
    | None -> None
    | Some line ->
        let glyph_at glyph =
          let n = String.length line and m = String.length glyph in
          let rec search i =
            if i + m > n then false
            else if String.sub line i m = glyph then
              let col = Tui.text_width (String.sub line 0 i) in
              abs (x - col) <= 1 || search (i + 1)
            else search (i + 1)
          in
          search 0
        in
        if not (glyph_at "\u{29c9}" || glyph_at "\u{2713}") then None
        else
          let layout = layout_of ~width:w state in
          let strip = if layout.tabs_horizontal then 1 else 0 in
          let _, _, _, offset = transcript_metrics state in
          (* body row 0 is the leading pad; history chunk rows
             start at 1 *)
          let history_row = offset + (y - strip) - 1 in
          let tui = tui state in
          let rows =
            Tui_message.assistant_footer_rows ~color:false
              ~theme:tui.Tui.theme
              ?model_name:
                (if tui.Tui.model_label <> "" then
                   Some tui.Tui.model_label
                 else None)
              ~thinking:
                (if tui.Tui.thinking_show then Tui_message.Show
                 else Hide)
              ~tps:tui.Tui.tps_show
              ~verbosity:(Tui_message.verbosity_of_string tui.Tui.session_verbosity)
              ~grouping:
                (if tui.Tui.session_grouping_auto then Tui_message.Grouping_auto
                 else Tui_message.Grouping_none)
              ~markdown:
                (if tui.Tui.session_markdown_source then Tui_message.Source
                 else Tui_message.Rendered)
              ~expanded_groups:state.live.expanded_reasoning_groups
              ~frame:state.live.frame
              ~diff_view:(diff_view_of_setting state)
              ~diff_wrap:(diff_wrap_of_setting state)
              ~width:(transcript_inner_width state)
              (Session.history tui.Tui.session)
          in
          match
            List.find_opt (fun (_, row) -> row = history_row) rows
          with
          | None -> None
          | Some (message_id, _) -> message_by_id state message_id

(* --- main step --- *)

(* viewer.tsx/pip.tsx mouse: header esc closes, a filmstrip card
   opens its item, a stage click toggles a playable video; the
   pip title's ⤢ expands and ✕ closes, its stage toggles.
   Plain click = release near the press anchor. *)
let media_mouse_click (state : state) kind x y =
  let plain =
    kind = `Release
    &&
    match state.mouse_press with
    | Some (px, py) -> abs (x - px) <= 2 && abs (y - py) <= 1
    | None -> false
  in
  if not plain then None
  else
    let w = width state and h = height state in
    let state = { state with mouse_press = None } in
    match state.panel with
    | Some (Image_preview, _) when state.media_viewer ->
        let margin = if Tui_screens.media_roomy ~height:h then 1 else 0 in
        let count = List.length state.media_items in
        if y = margin && x >= w - 5 then
          Some ({ (close_dialog state) with media_viewer = false }, Continue)
        else if
          Tui_screens.media_filmstrip ~height:h ~count
          && y >= h - margin - 5 && y < h - margin
        then
          let card_w, first, shown =
            Tui_screens.media_strip ~width:w ~count ~index:state.image_index
          in
          let total_w = (shown * card_w) + ((shown - 1) * 2) in
          let left = max 0 ((w - total_w) / 2) in
          let offset = (x - left) / (card_w + 2) in
          if
            x >= left && offset < shown
            && x - left - (offset * (card_w + 2)) < card_w
          then
            Some
              ( open_panel
                  {
                    state with
                    image_index = first + offset;
                    media_position = 0.;
                    media_playing = true;
                    media_zoom = 1.;
                  }
                  Image_preview,
                Continue )
          else Some (state, Continue)
        else
          (* stage click toggles a playable video (drag pans) *)
          (match List.nth_opt state.media_items state.image_index with
           | Some item when Tui_screens.media_is_playable item ->
               Some
                 ( open_panel
                     { state with media_playing = not state.media_playing }
                     Image_preview,
                   Continue )
           | _ -> Some (state, Continue))
    | None when state.dialog = None && state.pip_item <> None ->
        let pip_w = Tui_screens.media_pip_width ~width:w in
        let video_h =
          Tui_screens.media_pip_video_height ~width:pip_w ~height:h ()
        in
        let left, top =
          Tui_screens.media_pip_place ~width:w ~height:h ~pip_width:pip_w
            ~video_height:video_h ?moved:state.pip_moved ()
        in
        if x < left || x >= left + pip_w || y < top || y >= top + video_h + 2
        then None
        else if y = top && x = left + pip_w - 2 then
          Some ({ state with pip_item = None }, Continue)
        else if y = top && x = left + pip_w - 4 then Some (pip_expand state)
        else if y > top && y <= top + video_h then
          Some ({ state with pip_playing = not state.pip_playing }, Continue)
        else Some (state, Continue)
    | _ -> None

let rec step_term_event ?(now = Unix.gettimeofday ()) ?(hover = false)
    state (event : Tui_notty.term_event) =
  match event with
  | `Resize (width, height) ->
      let width, height = Tui_util.clamp_terminal_size width height in
      let app = state.live.app in
      let state =
        {
          state with
          live =
            {
              state.live with
              app =
                { app with width = max 1 width; height = max 1 height };
            };
        }
      in
      let content = (layout state).content_width in
      let state =
        {
          state with
          input =
      {
        state.input with
        width =
          input_width_of
            (if is_home state then min content 75 else content);
      };
        }
      in
      let state =
        if state.terminal_active then
          resize_terminal state ~cols:width ~rows:(max 1 (height - 1))
        else state
      in
      (state, Continue)
  | `End -> (state, Exit)
  | `Hover (x, y) ->
      (* No-button motion (1003 any-event). It must never act
         like a held-button Drag: clear any stale drag state
         first (a press anchor left over from a tab click made
         plain mouse movement auto-select transcript text), then
         run the hover paths. If nothing hover-visible changed,
         return the original state physically so the wiring loop
         can skip the repaint — motion reports arrive far faster
         than frames should. *)
      let sanitized =
        {
          state with
          mouse_press = None;
          tab_dragging = None;
          tab_preview = None;
          tab_did_drag = false;
          scrollbar_drag = None;
          sel_autoscroll = None;
          text_selecting = false;
          (* a selection still marked selecting when no button
             is held means its release was lost; drop it rather
             than leaving reverse-video stuck on screen *)
          text_selection =
            (if state.text_selecting then None
             else state.text_selection);
        }
      in
      let next, action =
        step_term_event ~now ~hover:true sanitized
          (`Mouse (`Drag, (x, y), []))
      in
      let unchanged =
        action = Continue
        && next.tab_hovered = state.tab_hovered
        && next.footer_hover = state.footer_hover
        && next.toast_hovered = state.toast_hovered
        (* the queue itself: a pause/resume transition under a
           stale hovered flag was discarded here, so the toast
           expired under the pointer and the next queued toast
           flashed in its place *)
        && next.toast_queue == state.toast_queue
        && next.update_hovered = state.update_hovered
        && next.go_selected = state.go_selected
        && next.workspace_changes_active
           = state.workspace_changes_active
        && next.dialog == state.dialog
        && next.panel == state.panel
        && next.connect_view == state.connect_view
        && next.live.Tui_live.permission
           == state.live.Tui_live.permission
        && next.live.Tui_live.phase = state.live.Tui_live.phase
        && next.text_selection = state.text_selection
        && next.tab_menu = state.tab_menu
        && sanitized.mouse_press = state.mouse_press
        && sanitized.tab_dragging = state.tab_dragging
        && sanitized.scrollbar_drag = state.scrollbar_drag
        && sanitized.text_selecting = state.text_selecting
        && sanitized.sel_autoscroll = state.sel_autoscroll
      in
      if unchanged then (state, Continue) else (next, action)
  | `Mouse (kind, (x, y), _)
    when (not hover)
         && (kind = `Drag || kind = `Release)
         && state.mouse_press = None && state.tab_dragging = None
         && state.scrollbar_drag = None && not state.text_selecting ->
      (* Motion/release with no press behind it: the release was
         lost outside the window or the terminal reports plain
         movement as button-held. It is hover, never a selection
         copy or a dialog/toast activation — moving the mouse
         over the transcript must not flash the clipboard toast. *)
      step_term_event ~now state (`Hover (x, y))
  | `Mouse (kind, (x, y), _)
    when media_mouse_click state kind x y <> None -> (
      match media_mouse_click state kind x y with
      | Some result -> result
      | None -> (state, Continue))
  | `Mouse (kind, (x, y), _) ->
      (* Mouse layer (dialog-select onMouseMove/Down/Up, dialog.tsx
         backdrop/esc/footer hover+click, toast hover/activate).
         notty reports Press/Drag/Release; Drag is the hover-move. *)
      let app = state.live.app in
      let state =
        {
          state with
          live = { state.live with app = { app with mouse = Some (x, y) } };
        }
      in
      let state =
        match kind with
        | `Press `Left ->
            (* multi-click (opentui): press 2 in the transcript
               selects the word, press 3 the line, within 500ms
               near the same cell; the span then drag-extends by
               word/line. Presses elsewhere reset the history
               (clearSelection resets multi-click). *)
            let layout = layout_of ~width:(width state) state in
            let strip = if layout.tabs_horizontal then 1 else 0 in
            let _, view, _, _ = transcript_metrics state in
            let in_transcript =
              state.dialog = None && state.panel = None
              && state.connect_view = None
              && not state.terminal_active
              && x >= layout.tabs_width
              && x < layout.tabs_width + layout.content_width
              && y >= strip && y < strip + view
            in
            (* diff viewer and dialogs are selectable surfaces
               too (dialog.tsx: a selection release copies and
               must not dismiss); clip is the full width there *)
            let on_diff =
              (match state.panel with
               | Some (Diff, _) -> true
               | _ -> false)
              && state.connect_view = None
              && not state.terminal_active
            in
            let on_dialog =
              state.panel = None && state.dialog <> None
              && state.connect_view = None
              && not state.terminal_active
            in
            let clip =
              if in_transcript then
                Some
                  ( layout.tabs_width,
                    layout.tabs_width + layout.content_width )
              else if on_diff || on_dialog then Some (0, width state)
              else None
            in
            if clip = None then
              {
                state with
                mouse_press = Some (x, y);
                text_selection = None;
                click_history = None;
                sel_behavior = `Cell;
                sel_anchor_span = None;
                sel_clip = None;
                sel_autoscroll = None;
              }
            else
              let clip_lo, clip_hi = Option.get clip in
              let count =
                match state.click_history with
                | Some (at, px, py, n)
                  when now -. at <= 0.5 && abs (x - px) <= 2
                       && abs (y - py) <= 1 ->
                    if n >= 3 then 1 else n + 1
                | _ -> 1
              in
              let behavior =
                match count with 2 -> `Word | 3 -> `Line | _ -> `Cell
              in
              let span =
                match behavior with
                | `Cell -> None
                | (`Word | `Line) as behavior ->
                    let lines =
                      render_lines ~color:false
                        ~width:(width state) ~height:(height state)
                        state
                    in
                    if behavior = `Word then
                      word_span_at ~clip_lo ~clip_hi lines x y
                    else line_span_at ~clip_lo ~clip_hi lines y
              in
              {
                state with
                mouse_press = Some (x, y);
                click_history = Some (now, x, y, count);
                sel_behavior = behavior;
                sel_anchor_span = span;
                sel_clip = clip;
                sel_autoscroll = None;
                text_selection = span;
                text_selecting = span <> None;
              }
        | _ -> state
      in
      let state =
        if kind = `Drag && state.tab_dragging = None then
          let layout = layout_of ~width:(width state) state in
          let over_tabs =
            if layout.tabs_horizontal then y = 0
            else x < layout.tabs_width
          in
          if over_tabs then state else { state with tab_hovered = None }
        else state
      in
      (* onMouseUp semantics with a small movement tolerance:
         a real trackpad click often releases a cell or two from
         the press cell, and requiring the exact cell made card
         and link clicks silently do nothing *)
      let plain_click =
        kind = `Release
        &&
        match state.mouse_press with
        | Some (px, py) -> abs (x - px) <= 2 && abs (y - py) <= 1
        | None -> false
      in
      (* the press anchor dies with the release; leaving it set
         made later hover motion look like a selection drag *)
      let state =
        if kind = `Release then { state with mouse_press = None }
        else state
      in
      let w = width state and h = height state in
      let theme = (tui state).Tui.theme in
      (* transcript scrollbar (opentui ScrollBar: draggable thumb,
         track press jumps): track column at the content column's
         right edge, same geometry as the image overlay *)
      let scrollbar =
        if
          (not state.screens.session_scrollbar)
          || state.dialog <> None || state.panel <> None
          || state.connect_view <> None || is_home state
        then None
        else
          let layout = layout_of ~width:w state in
          let total, view, max_offset, offset =
            transcript_metrics state
          in
          if total <= view then None
          else
            let strip = if layout.tabs_horizontal then 1 else 0 in
            let start, thumb =
              Tui_pixel.scrollbar_geometry ~height:view ~total ~view
                ~offset
            in
            Some
              ( layout.tabs_width + layout.content_width - 1,
                strip,
                view,
                max_offset,
                start,
                thumb )
      in
      let scrollbar_to state grab y =
        match scrollbar with
        | None -> state
        | Some (_, strip, view, max_offset, _, thumb) ->
            let start =
              max 0 (min (view - thumb) (y - strip - grab))
            in
            let offset =
              if view - thumb <= 0 then max_offset
              else start * max_offset / (view - thumb)
            in
            set_transcript_offset state offset
      in
      (* text selection (app.tsx onMouseUp copy-on-select,
         util/selection.ts): drag beyond click tolerance selects
         rendered cells; release copies in select mode, manual
         mode copies on right-click / Ctrl+C. Scrollbar and tab
         drags keep precedence. *)
      let sel_surface =
        state.connect_view = None && not state.terminal_active
        && (state.dialog <> None
           || (match state.panel with
               | None -> true
               | Some (Diff, _) -> true
               | Some _ -> false))
      in
      let sel_ok =
        sel_surface && state.scrollbar_drag = None
        && state.tab_dragging = None
      in
      (* Every layout is bounded, so a press in the tab
         strip/rail or the sidebar never starts a selection, and
         the drag endpoint clamps into the surface clip
         (highlight and copy clip to the same bounds as a second
         guard). Diff/dialog surfaces clip to the full width and
         the screen height; the transcript endpoint may run past
         the bottom edge to arm autoscroll. *)
      let sel_layout = layout_of ~width:w state in
      let sel_strip = if sel_layout.tabs_horizontal then 1 else 0 in
      let sel_lo, sel_hi =
        match state.sel_clip with
        | Some (lo, hi) -> (lo, hi - 1)
        | None ->
            ( sel_layout.tabs_width,
              sel_layout.tabs_width + sel_layout.content_width - 1 )
      in
      let in_transcript (px, py) =
        px >= sel_lo && px <= sel_hi
        && (state.dialog <> None
           || (match state.panel with Some (Diff, _) -> true | _ -> false)
           || py >= sel_strip)
      in
      let clamp_sel (px, py) =
        if state.dialog <> None
           || (match state.panel with Some (Diff, _) -> true | _ -> false)
        then (max sel_lo (min sel_hi px), max 0 (min (h - 1) py))
        else (max sel_lo (min sel_hi px), max sel_strip py)
      in
      let sel_dragging =
        sel_ok && kind = `Drag
        &&
        match state.mouse_press with
        | Some ((px, py) as anchor) ->
            in_transcript anchor
            && (state.sel_anchor_span <> None
                || abs (x - px) > 2 || abs (y - py) > 1)
        | None -> false
      in
      (* pointer beyond the transcript edge while selecting:
         arm autoscroll (tick steps it); back inside disarms *)
      let autoscroll =
        if
          (sel_dragging || (sel_ok && kind = `Drag && state.text_selecting))
          && state.dialog = None && state.panel = None
        then
          let layout = layout_of ~width:w state in
          let strip = if layout.tabs_horizontal then 1 else 0 in
          let _, view, _, _ = transcript_metrics state in
          if y <= strip then Some (-1, x, now -. 0.05)
          else if y >= strip + view then Some (1, x, now -. 0.05)
          else None
        else state.sel_autoscroll
      in
      let steer_click_hit =
        if
          plain_click && state.dialog = None && state.panel = None
          && state.connect_view = None && state.text_selection = None
          && not (is_home state)
        then
          let steer =
            List.filter
              (fun entry ->
                entry.pending_delivery = Steer
                && entry.pending_session_id
                   = Session.id (tui state).Tui.session)
              state.queued
          in
          if steer = [] then None
          else
            let lines =
              render_lines ~color:false ~width:w ~height:h state
            in
            List.find_opt
              (fun entry ->
                let first =
                  match String.split_on_char '\n' entry.pending_text with
                  | [] -> ""
                  | line :: _ -> String.trim line
                in
                if first = "" then false
                else
                  let rows =
                    lines
                    |> List.mapi (fun i line -> (i, line))
                    |> List.filter (fun (_, line) ->
                           let rec contains j =
                             j + String.length first
                             <= String.length line
                             && (String.sub line j (String.length first)
                                 = first
                                 || contains (j + 1))
                           in
                           contains 0)
                    |> List.map fst
                  in
                  match List.rev rows with
                  | last :: _ ->
                      let span =
                        List.length
                          (String.split_on_char '\n' entry.pending_text)
                      in
                      y >= last && y < last + max 1 span + 1
                  | [] -> false)
              steer
        else None
      in
      let goal_click =
        plain_click && state.dialog = None && state.panel = None
        && state.connect_view = None && state.goal_view <> None
        &&
        let label =
          Tui_screens.goal_footer_label
            (Option.get state.goal_view).goal_status
        in
        let lines = render_lines ~color:false ~width:w ~height:h state in
        match List.nth_opt lines y with
        | None -> false
        | Some line ->
            let rec find j =
              j + String.length label <= String.length line
              && (String.sub line j (String.length label) = label
                  || find (j + 1))
            in
            let rec start j =
              if j + String.length label > String.length line then -1
              else if String.sub line j (String.length label) = label
              then j
              else start (j + 1)
            in
            find 0
            && x >= start 0
            && x < start 0 + Tui.text_width label + 2
      in
      if goal_click then (open_goal state state.goal_view, Continue)
      else if state.tab_menu <> None then
        (* TabContextMenu portal: backdrop mouseDown closes,
           hover highlights actionable rows, mouseUp runs *)
        match tab_menu_geometry state with
        | None -> ({ state with tab_menu = None }, Continue)
        | Some (left, top, menu_width, menu_height, actions, _) ->
            let inside =
              x >= left && x < left + menu_width && y >= top
              && y < top + menu_height
            in
            let index = y - top in
            let action = if inside then List.nth_opt actions index else None in
            (match kind with
             | `Drag ->
                 let selected =
                   match action with
                   | Some a when a.menu_run -> Some index
                   | _ -> None
                 in
                 (match state.tab_menu with
                  | Some (mx, my, sid, title, _) ->
                      ( {
                          state with
                          tab_menu = Some (mx, my, sid, title, selected);
                        },
                        Continue )
                  | None -> (state, Continue))
             | `Press `Right -> ({ state with tab_menu = None }, Continue)
             | `Press `Left when not inside ->
                 ({ state with tab_menu = None }, Continue)
             | `Release -> (
                 match action with
                 | Some a when a.menu_run && plain_click ->
                     run_tab_menu_action state index
                 | _ -> (state, Continue))
             | _ -> (state, Continue))
      else if
        kind = `Press `Right && state.dialog = None
        && state.panel = None && state.connect_view = None
        && (let layout = layout_of ~width:w state in
            if layout.tabs_horizontal then y = 0
            else x < layout.tabs_width)
      then
        (* session-tabs.tsx onMouseDown button=2: tab menu;
           the + / draft new-session tab lists Recently closed *)
        let layout = layout_of ~width:w state in
        let target =
          if layout.tabs_horizontal && y = 0 then
            match Tui_sidebar.tab_at_horizontal ~width:w state.tabs x with
            | Some (_, tab, _) ->
                if tab.Tui_sidebar.draft then Some (None, None)
                else
                  Some
                    ( Some tab.Tui_sidebar.session_id,
                      tab.Tui_sidebar.title )
            | None ->
                if Tui_sidebar.add_at_horizontal ~width:w state.tabs x
                then Some (None, None)
                else None
          else if (not layout.tabs_horizontal) && x < layout.tabs_width
          then
            match
              Tui_sidebar.tab_at_vertical ~width:layout.tabs_width
                state.tabs y
            with
            | Some (_, tab) ->
                if tab.Tui_sidebar.draft then Some (None, None)
                else
                  Some
                    ( Some tab.Tui_sidebar.session_id,
                      tab.Tui_sidebar.title )
            | None -> None
          else None
        in
        (match target with
         | Some (session_id, title) ->
             ( {
                 state with
                 tab_menu = Some (x, y, session_id, title, None);
                 tab_dragging = None;
                 text_selection = None;
               },
               Continue )
         | None -> (state, Continue))
      else if
        plain_click && state.dialog = None && state.panel = None
        && state.connect_view = None && state.text_selection = None
        && location_unavailable state <> None
        && visible_form state = None
        && not (awaiting_visible_permission state)
        && y = h - 2
      then
        (* location-missing.tsx Choose directory button *)
        ( open_dialog
            {
              state with
              workspace_recovery = true;
              screens =
                {
                  state.screens with
                  workspace_project_id =
                    (tui state).Tui.session.projectID;
                  workspace_current_directory =
                    location_unavailable state;
                };
            }
            Workspaces,
          Continue )
      else if steer_click_hit <> None then
        (* routes/session UserMessage onMouseUp: pending steer
           row opens Pending steer dialog *)
        let entry = Option.get steer_click_hit in
        ( open_dialog
            { state with pending_steer_target = Some entry.pending_id }
            Pending_steer,
          Continue )
      else if sel_dragging then
        let anchor = Option.get state.mouse_press in
        let selection =
          match (state.sel_behavior, state.sel_anchor_span) with
          | (`Word | `Line) as behavior, Some span ->
              Some
                (extend_span ~clip_lo:sel_lo ~clip_hi:(sel_hi + 1)
                   (render_lines ~color:false ~width:w ~height:h state)
                   behavior span x y)
          | _ -> Some (anchor, (x, y))
        in
        ( { state with
            text_selection =
              (match selection with
               | Some (a, b) -> Some (a, clamp_sel b)
               | None -> None);
            text_selecting = true;
            sel_autoscroll = autoscroll;
          },
          Continue )
      else if sel_ok && kind = `Release && state.text_selecting then
        let selection =
          match (state.sel_behavior, state.sel_anchor_span) with
          | (`Word | `Line) as behavior, Some span
            when state.mouse_press = None
                 || (match state.mouse_press with
                     | Some (px, py) ->
                         abs (x - px) > 2 || abs (y - py) > 1
                     | None -> false) ->
              Some
                (extend_span ~clip_lo:sel_lo ~clip_hi:(sel_hi + 1)
                   (render_lines ~color:false ~width:w ~height:h state)
                   behavior span x y)
          | (`Word | `Line), Some span -> Some span
          | _ -> (
              match state.text_selection with
              | Some (anchor, _) -> Some (anchor, (x, y))
              | None -> None)
        in
        let state =
          {
            state with
            text_selection = selection;
            text_selecting = false;
            sel_autoscroll = None;
          }
        in
        if copy_on_select_enabled state then
          match selection with
          | Some sel ->
              let text = selection_copy_text state sel in
              if text = "" then (state, Continue)
              else
                ( show_toast state
                    (Tui_screens.toast_make
                       ~variant:Tui_screens.Toast_info
                       "Copied to clipboard"),
                  Copy_selection text )
          | None -> (state, Continue)
        else (state, Continue)
      else if
        sel_ok && kind = `Press `Right
        && not (copy_on_select_enabled state)
        && state.text_selection <> None
      then
        let text =
          selection_copy_text state (Option.get state.text_selection)
        in
        if text = "" then (state, Continue)
        else
          ( show_toast state
              (Tui_screens.toast_make ~variant:Tui_screens.Toast_info
                 "Copied to clipboard"),
            Copy_selection text )
      else if state.scrollbar_drag <> None then
        match kind with
        | `Drag ->
            let grab = Option.get state.scrollbar_drag in
            (scrollbar_to state grab y, Continue)
        | `Release ->
            ({ state with scrollbar_drag = None }, Continue)
        | _ -> (state, Continue)
      else if
        kind = `Press `Left
        &&
        match scrollbar with
        | Some (track_x, strip, view, _, _, _) ->
            x = track_x && y >= strip && y < strip + view
        | None -> false
      then
        let _, strip, _, _, start, thumb = Option.get scrollbar in
        let grab =
          if y >= strip + start && y < strip + start + thumb then
            y - strip - start
          else thumb / 2
        in
        ( scrollbar_to { state with scrollbar_drag = Some grab } grab y,
          Continue )
      else if
        awaiting_visible_permission state && not (is_home state)
        && state.dialog = None && state.panel = None
        && state.connect_view = None
        &&
        (* only the actions row belongs to the footer; wheel,
           tab clicks, selection and copy keep working over
           the transcript while the ask is pending *)
        (match kind with
         | `Drag | `Release ->
             let layout = layout_of ~width:w state in
             let pad = if layout.content_width < 44 then 1 else 2 in
             let inner = max 1 (layout.content_width - (2 * pad)) in
             let box =
               Tui_live.permission_lines ~color:false
                 ~diff_view:(diff_view_setting state)
                 ~diff_wrap:(diff_wrap_of_setting state) ~width:inner
                 state.live
             in
             let box_top = h - 1 - List.length box in
             let actions_y = box_top + List.length box - 2 in
             y = actions_y
             && Tui_live.permission_option_at ~width:inner state.live
                  (x - (layout.tabs_width + pad))
                <> None
         | _ -> false)
      then
        (* permission.tsx actions: hover selects, mouseUp confirms;
           box sits above the bottom pad row, actions row is
           box_height-2 from its top *)
        let layout = layout_of ~width:w state in
        let pad = if layout.content_width < 44 then 1 else 2 in
        let inner = max 1 (layout.content_width - (2 * pad)) in
        let box =
          Tui_live.permission_lines ~color:false ~diff_view:(diff_view_setting state)
            ~diff_wrap:(diff_wrap_of_setting state) ~width:inner state.live
        in
        let box_top = h - 1 - List.length box in
        let actions_y = box_top + List.length box - 2 in
        let box_x = layout.tabs_width + pad in
        let option =
          if y = actions_y then
            Tui_live.permission_option_at ~width:inner state.live (x - box_x)
          else None
        in
        match (kind, option) with
        | `Drag, Some option ->
            ( { state with
                live = Tui_live.permission_select state.live option
              },
              Continue )
        | `Release, Some option when plain_click ->
            let live = Tui_live.permission_select state.live option in
            let live, action =
              Tui_live.step_term_event ~now live (`Key (`ASCII 'M', [ `Ctrl ]))
            in
            let state = { state with live } in
            (match action with
             | Tui_live.Permission_reply reply ->
                 ( { state with permission_owner = None },
                   Permission_reply reply )
             | _ -> (state, Continue))
        | _ -> (state, Continue)
      else
      let strip_layout = layout_of ~width:w state in
      if
        strip_layout.tabs_width > 0 && state.panel = None
        && state.dialog = None && state.connect_view = None
        && (x < strip_layout.tabs_width || state.tab_dragging <> None)
      then
        (* vertical tab rail: click activates, drag reorders with
           preview (session-tabs.tsx; the rail previously had no
           mouse handling at all) *)
        let tabs = state.tabs.Tui_sidebar.tabs in
        let hit =
          if x < strip_layout.tabs_width then
            Tui_sidebar.tab_at_vertical ~width:strip_layout.tabs_width
              state.tabs y
          else None
        in
        match kind with
        | `Press `Left -> (
            match hit with
            | Some (_, tab) ->
                ( {
                    state with
                    tab_dragging = Some tab.Tui_sidebar.session_id;
                    tab_did_drag = false;
                    tab_preview = None;
                  },
                  Continue )
            | None -> (state, Continue))
        | `Drag -> (
            match state.tab_dragging with
            | Some source ->
                let target =
                  match
                    Tui_sidebar.tab_at_vertical
                      ~width:strip_layout.tabs_width state.tabs y
                  with
                  | Some (index, _) -> index
                  | None ->
                      if y <= 0 then 0 else List.length tabs - 1
                in
                let ordered =
                  match state.tab_preview with
                  | Some (id, at) -> Tui_sidebar.move_tab tabs id at
                  | None -> tabs
                in
                let source_index =
                  let rec go i = function
                    | [] -> None
                    | t :: rest ->
                        if t.Tui_sidebar.session_id = source then Some i
                        else go (i + 1) rest
                  in
                  go 0 ordered
                in
                ( {
                    state with
                    tab_did_drag = true;
                    tab_preview =
                      (if source_index = Some target then
                         state.tab_preview
                       else Some (source, target));
                  },
                  Continue )
            | None ->
                let hovered =
                  Option.map
                    (fun (_, tab) -> tab.Tui_sidebar.session_id)
                    hit
                in
                ( {
                    state with
                    tab_hovered = hovered;
                    tab_marquee_offset =
                      (if hovered = state.tab_hovered then
                         state.tab_marquee_offset
                       else 0);
                  },
                  Continue ))
        | `Release when state.tab_dragging <> None -> (
            let source = Option.get state.tab_dragging in
            (* close glyph: one cell in from the rail right edge on
               the tab title row, only while hovered (session-tabs
               rail) *)
            let close_hit =
              if state.tab_did_drag then None
              else
                match hit with
                | Some (_, tab)
                  when tab.Tui_sidebar.session_id = source
                       && x = strip_layout.tabs_width - 2 ->
                    let compact =
                      strip_layout.tabs_width
                      < Tui_sidebar.tabs_compact_breakpoint
                    in
                    if compact then None else Some tab
                | _ -> None
            in
            match close_hit with
            | Some tab ->
                let tabs_state, _ =
                  Tui_sidebar.close_tab_by_id state.tabs
                    tab.Tui_sidebar.session_id
                in
                ( {
                    state with
                    tabs = tabs_state;
                    tab_hovered = None;
                    tab_dragging = None;
                    tab_preview = None;
                    tab_did_drag = false;
                  },
                  Command
                    ("session.tab.closed:" ^ tab.Tui_sidebar.session_id)
                )
            | None ->
            let tabs_state =
              match state.tab_preview with
              | Some (id, at) when id = source && state.tab_did_drag ->
                  {
                    state.tabs with
                    Tui_sidebar.tabs =
                      Tui_sidebar.move_tab state.tabs.Tui_sidebar.tabs
                        id at;
                  }
              | _ -> state.tabs
            in
            let tabs_state, _ = Tui_sidebar.activate tabs_state source in
            ( {
                state with
                tabs = tabs_state;
                tab_dragging = None;
                tab_preview = None;
                tab_did_drag = false;
              },
              Activate_session source ))
        | _ -> (state, Continue)
      else if
      (* horizontal tab strip: hover marquee + close \u{00d7},
         click activates (session-tabs.tsx) *)
        strip_layout.tabs_horizontal && state.panel = None
        && state.dialog = None && state.connect_view = None
        && (y = 0 || state.tab_dragging <> None)
      then
        let tabs = state.tabs.Tui_sidebar.tabs in
        (* hit geometry shared with render_tabs_horizontal:
           visible window, overflow markers, cell width *)
        let hit =
          if y = 0 then
            Tui_sidebar.tab_at_horizontal ~width:w state.tabs x
          else None
        in
        let hovered_tab =
          Option.map (fun (_, tab, _) -> tab) hit
        in
        match kind with
        | `Press `Left when y = 0 -> (
            (* session-tabs.tsx onMouseDown: begin potential drag
               (close x excluded, it closes on click) *)
            match hit with
            | Some (_, tab, close_x) when x <> close_x ->
                ( {
                    state with
                    tab_dragging = Some tab.Tui_sidebar.session_id;
                    tab_did_drag = false;
                    tab_preview = None;
                  },
                  Continue )
            | _ -> (state, Continue))
        | `Drag -> (
            match state.tab_dragging with
            | Some source ->
                (* drag(): target index clamped, preview reorder *)
                let target =
                  match
                    Tui_sidebar.tab_at_horizontal ~width:w
                      state.tabs x
                  with
                  | Some (index, _, _) -> index
                  | None ->
                      if x <= 0 then 0 else List.length tabs - 1
                in
                let ordered =
                  match state.tab_preview with
                  | Some (id, at) -> Tui_sidebar.move_tab tabs id at
                  | None -> tabs
                in
                let source_index =
                  let rec go i = function
                    | [] -> None
                    | t :: rest ->
                        if t.Tui_sidebar.session_id = source then Some i
                        else go (i + 1) rest
                  in
                  go 0 ordered
                in
                ( {
                    state with
                    tab_did_drag = true;
                    tab_preview =
                      (if source_index = Some target then
                         state.tab_preview
                       else Some (source, target));
                  },
                  Continue )
            | None ->
                let hovered =
                  Option.map
                    (fun t -> t.Tui_sidebar.session_id)
                    hovered_tab
                in
                ( {
                    state with
                    tab_hovered = hovered;
                    tab_marquee_offset =
                      (if hovered = state.tab_hovered then
                         state.tab_marquee_offset
                       else 0);
                  },
                  Continue ))
        | `Release when state.tab_dragging <> None && state.tab_did_drag ->
            (* release(): move to preview index, select source,
               suppress the synthetic click on the drop target *)
            let source = Option.get state.tab_dragging in
            let tabs_state =
              match state.tab_preview with
              | Some (id, at) when id = source ->
                  {
                    state.tabs with
                    Tui_sidebar.tabs =
                      Tui_sidebar.move_tab state.tabs.Tui_sidebar.tabs
                        id at;
                  }
              | _ -> state.tabs
            in
            let tabs_state, _ = Tui_sidebar.activate tabs_state source in
            ( {
                state with
                tabs = tabs_state;
                tab_dragging = None;
                tab_preview = None;
                tab_did_drag = false;
              },
              Activate_session source )
        | `Release when plain_click && y = 0 -> (
            match hit with
            | None
              when Tui_sidebar.add_at_horizontal ~width:w state.tabs x ->
                dispatch_command state "session.new"
            | None -> (state, Continue)
            | Some (_, tab, close_x) ->
                if x = close_x then
                  let tabs_state, _ =
                    Tui_sidebar.close_tab_by_id state.tabs
                      tab.Tui_sidebar.session_id
                  in
                  ( {
                      state with
                      tabs = tabs_state;
                      tab_hovered = None;
                      tab_dragging = None;
                      tab_preview = None;
                    },
                    Command
                      ("session.tab.closed:" ^ tab.Tui_sidebar.session_id)
                  )
                else
                  let tabs_state, _ =
                    Tui_sidebar.activate state.tabs
                      tab.Tui_sidebar.session_id
                  in
                  ( {
                      state with
                      tabs = tabs_state;
                      tab_dragging = None;
                      tab_preview = None;
                    },
                    Activate_session tab.Tui_sidebar.session_id ))
        | _ -> (state, Continue)
      else
      (match state.connect_view with
       | Some view -> step_connect_mouse state view kind ~x ~y
       | None -> (
      match (state.panel, state.dialog) with
       | Some (Rename, _), _ -> (
           let lay = Tui_pixel.prompt_layout ~width:w ~height:h () in
           match kind with
           | `Release ->
               if
                 y = lay.prompt_button_y
                 && x >= lay.prompt_button_x
                 && x < lay.prompt_button_x + lay.prompt_button_width
               then
                 match Tui_effects.rename_submit state.rename_text with
                 | Tui_effects.Rename_noop -> (state, Continue)
                 | Rename_submit title ->
                     ( close_dialog state,
                       Rename_submit
                         (Session.id (tui state).Tui.session, title) )
               else if
                 x < lay.prompt_box_x
                 || x >= lay.prompt_box_x + lay.prompt_box_width
                 || y < lay.prompt_box_y
                 || y >= lay.prompt_button_y + 2
                 || (y = lay.prompt_box_y + 1
                     && x
                        >= lay.prompt_box_x + lay.prompt_box_width
                           - Tui_dialog.dialog_inset - 3
                     && x
                        < lay.prompt_box_x + lay.prompt_box_width
                          - Tui_dialog.dialog_inset)
               then (close_dialog state, Continue)
               else (state, Continue)
           | _ -> (state, Continue))
       | Some
           ( ( Go_upsell | Go_upsell_connect | Btw | Goal_panel
             | Execute_panel | Alert | Export_options | Export_result
             | Workspace_changes ) as pkind,
             _ ),
           _ -> (
           (* feature dialogs: wheel scrolls the scrollbox panels,
              plain click opens a link (ui/link.tsx clickedLink),
              button labels hover/click like the original
              onMouseOver/onMouseUp, backdrop/esc closes *)
           match kind with
           | `Press (`Scroll direction)
             when List.mem pkind
                    [ Btw; Goal_panel; Execute_panel; Workspace_changes ]
             ->
               let state, delta = scroll_step state direction in
               let total =
                 match pkind with
                 | Btw ->
                     List.length
                       (String.split_on_char '\n' state.btw_answer)
                 | Workspace_changes ->
                     List.length state.workspace_changes
                 | _ -> 100000
               in
               let max_height =
                 match pkind with
                 | Btw ->
                     Tui_screens.btw_max_height ~terminal_height:h
                 | Goal_panel ->
                     Tui_screens.goal_max_height ~terminal_height:h
                 | Execute_panel ->
                     Tui_screens.execute_max_height ~terminal_height:h
                 | _ -> min (List.length state.workspace_changes) 8
               in
               let offset =
                 max 0
                   (min (state.screen_scroll + delta)
                      (max 0 (total - max_height)))
               in
               ( open_panel { state with screen_scroll = offset } pkind,
                 Continue )
           | `Drag | `Release ->
               let lines = feature_panel_lines state pkind in
               let link =
                 if plain_click then
                   Tui_notty.link_at_lines lines ~x ~y
                 else None
               in
               (match link with
                | Some url -> (state, Open_url url)
                | None -> (
                    (* button label -> key it triggers *)
                    let buttons =
                      match pkind with
                      | Go_upsell ->
                          List.map
                            (fun action -> (action, `Go action))
                            Tui_screens.go_upsell_actions
                      | Workspace_changes when not (new_designs state)
                        ->
                          [ ("  no  ", `Workspace "no");
                            ("  yes  ", `Workspace "yes") ]
                      | Alert -> [ ("   ok   ", `Key 'M') ]
                      | Export_options when not (new_designs state) ->
                          [ ("Copy", `Export "copy");
                            ("Export", `Export "export") ]
                      | Btw -> [ ("copy response", `Char 'c');
                                 ("✓ copied", `Char 'c') ]
                      | Goal_panel ->
                          [ ("pause", `Char 'p'); ("resume", `Char 'r');
                            ("clear", `Char 'x') ]
                      | Execute_panel ->
                          [ ("copy code", `Char 'c');
                            ("copy output", `Char 'o') ]
                      | Export_result ->
                          [ ("copy path", `Char 'c') ]
                      | _ -> []
                    in
                    let hit =
                      List.find_opt
                        (fun (label, _) -> label_at lines label ~x ~y)
                        buttons
                    in
                    match (kind, hit) with
                    | `Drag, Some (_, `Go action) ->
                        (* onMouseOver selects *)
                        ( open_panel
                            { state with go_selected = action } Go_upsell,
                          Continue )
                    | `Drag, Some (_, `Workspace choice) ->
                        ( open_panel
                            {
                              state with
                              workspace_changes_active = choice;
                            }
                            Workspace_changes,
                          Continue )
                    | `Release, Some (_, `Go action) when plain_click ->
                        go_upsell_run
                          { state with go_selected = action } action
                    | `Release, Some (_, `Workspace choice)
                      when plain_click ->
                        ( close_dialog state,
                          Workspace_changes_choice choice )
                    | `Release, Some (_, `Export action)
                      when plain_click ->
                        ( close_dialog state,
                          Export_confirm (state.export_options, action) )
                    | `Release, Some (_, `Char c) when plain_click ->
                        step_term_event ~now state
                          (`Key (`ASCII c, []))
                    | `Release, Some (_, `Key _) when plain_click ->
                        step_term_event ~now state
                          (`Key (`ASCII 'M', [ `Ctrl ]))
                    | `Release, _ ->
                        (* backdrop / esc label closes; workspace
                           changes resolves as cancel *)
                        let bw =
                          Tui_pixel.box_width ~width:w
                            (match pkind with
                             | Btw -> Tui_dialog.Large
                             | Execute_panel -> Tui_dialog.Xlarge
                             | _ -> Tui_dialog.Medium)
                        in
                        let box_x = max 0 ((w - bw) / 2) in
                        let box_y =
                          if pkind = Go_upsell && h < 22 then 0
                          else
                            int_of_float
                              (Float.ceil (float_of_int h /. 4.0))
                        in
                        if
                          x < box_x || x >= box_x + bw || y < box_y
                          || y >= box_y + 3 + List.length lines + 3
                          || (y = box_y + 1
                              && x
                                 >= box_x + bw
                                    - Tui_dialog.dialog_inset - 3
                              && x
                                 < box_x + bw
                                   - Tui_dialog.dialog_inset)
                        then
                          if pkind = Workspace_changes then
                            ( close_dialog state,
                              Workspace_changes_cancel )
                          else if pkind = Go_upsell_connect then
                            (close_dialog state, Go_connect_cancel)
                          else if pkind = Export_result then
                            (close_dialog state, Export_result_close)
                          else (close_dialog state, Continue)
                        else (state, Continue)
                    | _ -> (state, Continue)))
           | _ -> (state, Continue))
       | Some (Diff, _), _ ->
           (* fullscreen diff viewer: no backdrop dismiss;
              plain clicks land here only when they did not form
              a selection (selection release copies above) *)
           (state, Continue)
       | Some (_, panel), _ -> (
           (* backdrop / esc label closes the panel dialog *)
           let bw = Tui_pixel.box_width ~width:w panel.size in
           let box_x = max 0 ((w - bw) / 2) in
           let box_y =
             int_of_float (Float.ceil (float_of_int h /. 4.0))
           in
           match kind with
           | `Release
             when x < box_x || x >= box_x + bw || y < box_y
                  || y
                     >= box_y + 3 + List.length panel.lines
                        + (if panel.footer_actions = [] then 1 else 3)
                  || (y = box_y + 1
                      && x >= box_x + bw - Tui_dialog.dialog_inset - 3
                      && x < box_x + bw - Tui_dialog.dialog_inset) ->
               (close_dialog state, Continue)
           | _ -> (state, Continue))
       | None, Some (dialog_kind, dialog) -> (
           let mouse_kind =
             match kind with
             | `Drag -> Some Tui_dialog.Mouse_move
             | `Press `Left -> Some Tui_dialog.Mouse_down
             | `Release -> Some Tui_dialog.Mouse_up
             | `Press (`Scroll `Down) -> None
             | `Press (`Scroll `Up) -> None
             | `Press _ -> None
           in
           (* footer hover highlight follows the pointer *)
           let footer_hover =
             Tui_dialog.footer_action_at ~width:w ~height:h dialog ~x ~y
           in
           let state = { state with footer_hover } in
           match (kind, mouse_kind) with
           | `Press (`Scroll direction), _ ->
               (* dialog-select.tsx scrollbox wheel: view scrolls,
                  selection stays *)
               let state, delta = scroll_step state direction in
               let dialog =
                 Tui_dialog.wheel_step ~width:w ~height:h dialog delta
               in
               ( { state with dialog = Some (dialog_kind, dialog) },
                 Continue )
           | _, None -> (state, Continue)
           | _, Some mouse_kind -> (
               let dialog, action =
                 Tui_dialog.mouse_step ~width:w ~height:h dialog
                   mouse_kind ~x ~y
               in
               match action with
               | Tui_dialog.Mouse_continue ->
                   ( dialog_on_move
                       { state with dialog = Some (dialog_kind, dialog) }
                       dialog_kind dialog,
                     Continue )
               | Tui_dialog.Mouse_close -> (close_dialog state, Continue)
               | Tui_dialog.Mouse_select value ->
                   select_dialog
                     { state with dialog = Some (dialog_kind, dialog) }
                     dialog_kind value
               | Tui_dialog.Mouse_footer index -> (
                   let state =
                     { state with dialog = Some (dialog_kind, dialog) }
                   in
                   match
                    (if index < 0 then None
                     else List.nth_opt dialog.footer_actions index)
                  with
                   | Some (_, key) ->
                       let event =
                         if
                           String.length key > 5
                           && String.sub key 0 5 = "ctrl+"
                         then
                           Some
                             (`Key (`ASCII key.[5], [ `Ctrl ])
                              : Tui_notty.term_event)
                         else if key = "enter" then
                           Some (`Key (`Enter, []) : Tui_notty.term_event)
                         else None
                       in
                       (match event with
                        | Some event -> step_term_event ~now state event
                        | None -> (state, Continue))
                   | None -> (state, Continue))))
       | None, None -> (
           match kind with
           | `Press (`Scroll direction) ->
               let state, delta = scroll_step state direction in
               let layout = layout_of ~width:w state in
               let sidebar_x = layout.tabs_width + layout.content_width in
               if
                 layout.sidebar_width > 0 && x >= sidebar_x
                 && x < sidebar_x + layout.sidebar_width
               then
                 (* sidebar.tsx scrollbox wheel *)
                 let strip = if layout.tabs_horizontal then 1 else 0 in
                 let body_height = max 1 (h - strip) in
                 ( {
                     state with
                     sidebar =
                       Tui_sidebar.scroll_sidebar
                         ~body_height:(max 0 (body_height - 5))
                         ~delta state.sidebar;
                   },
                   Continue )
               else
                 (* transcript scrollbox wheel: independent scroll
                    state, unsticks from the bottom *)
                 (move_transcript state delta, Continue)
           | _ when plain_click -> (
               (* sidebar/mcp.tsx + todo.tsx: header onMouseDown
                  folds (>2 rows, persisted view), MCP row
                  onMouseUp opens DialogMcp initialServer with
                  details on failed *)
               let sidebar_hit =
                 let layout = layout_of ~width:w state in
                 if layout.sidebar_width = 0 then Tui_sidebar.Hit_none
                 else
                   let strip = if layout.tabs_horizontal then 1 else 0 in
                   let body_height = max 1 (h - strip) in
                   Tui_sidebar.sidebar_hit
                     ~width:layout.sidebar_width ~height:body_height
                     state.sidebar
                     ~x:(x - layout.tabs_width - layout.content_width)
                     ~y:(y - strip)
               in
               match sidebar_hit with
               | Tui_sidebar.Hit_mcp_header
                 when List.length state.sidebar.mcp > 2 ->
                   let sidebar = Tui_sidebar.toggle_mcp state.sidebar in
                   ( { state with sidebar },
                     Sidebar_mcp_open_changed sidebar.mcp_open )
               | Tui_sidebar.Hit_todo_header
                 when List.length state.sidebar.todos > 2 ->
                   let sidebar = Tui_sidebar.toggle_todo state.sidebar in
                   ( { state with sidebar },
                     Sidebar_todo_open_changed sidebar.todo_open )
               | Tui_sidebar.Hit_mcp_row name -> (
                   match
                     List.find_opt
                       (fun (server : Tui_dialogs.mcp_server) ->
                         server.name = name)
                       state.mcp_servers
                   with
                   | Some server when server.status = "failed" ->
                       select_dialog (open_dialog state Mcps) Mcps name
                   | Some _ ->
                       let state = open_dialog state Mcps in
                       let index =
                         let rec go i = function
                           | [] -> 0
                           | (server : Tui_dialogs.mcp_server) :: _
                             when server.name = name -> i
                           | _ :: rest -> go (i + 1) rest
                         in
                         go 0 state.mcp_servers
                       in
                       ( (match state.dialog with
                          | Some (kind, dialog) ->
                              {
                                state with
                                dialog =
                                  Some
                                    ( kind,
                                      {
                                        dialog with
                                        Tui_dialog.selected = index;
                                      } );
                              }
                          | None -> state),
                         Continue )
                   | None -> (open_dialog state Mcps, Continue))
               | _ -> (
               (* sidebar/footer.tsx getting-started card: ✕
                  dismisses (persisted), Connect provider row
                  dispatches provider.connect *)
               let onboarding_click =
                 let layout = layout_of ~width:w state in
                 if
                   layout.sidebar_width = 0
                   || not state.sidebar.Tui_sidebar.onboarding
                 then None
                 else
                   let strip = if layout.tabs_horizontal then 1 else 0 in
                   let body_height = max 1 (h - strip) in
                   let lines =
                     Tui_sidebar.render_sidebar ~color:false
                       ~width:layout.sidebar_width ~height:body_height
                       state.sidebar
                   in
                   let find_row needle =
                     let rec go i = function
                       | [] -> None
                       | line :: rest ->
                           let rec contains j =
                             j + String.length needle
                             <= String.length line
                             && (String.sub line j (String.length needle)
                                 = needle
                                 || contains (j + 1))
                           in
                           if contains 0 then Some (strip + i)
                           else go (i + 1) rest
                     in
                     go 0 lines
                   in
                   let sidebar_x =
                     layout.tabs_width + layout.content_width
                   in
                   match find_row "Getting started" with
                   | Some row
                     when y = row
                          && x >= sidebar_x + layout.sidebar_width - 5
                          && x < sidebar_x + layout.sidebar_width ->
                       Some `Dismiss
                   | _ -> (
                       match find_row "Connect provider" with
                       | Some row
                         when y = row && x >= sidebar_x
                              && x < sidebar_x + layout.sidebar_width ->
                           Some `Connect
                       | _ -> None)
               in
               match onboarding_click with
               | Some `Dismiss ->
                   ( {
                       state with
                       sidebar =
                         {
                           state.sidebar with
                           Tui_sidebar.onboarding = false;
                         };
                     },
                     Onboarding_dismiss )
               | Some `Connect -> dispatch_command state "provider.connect"
               | None -> (
               (* home UpdateNotification onMouseUp: remote
                  dismisses, installed exits, available opens
                  the update dialog *)
               let home =
                 Session.history (tui state).Tui.session = []
                 && not (is_running state)
               in
               let update_click =
                 if
                 not home || state.update_dismissed
                 || List.mem "opencode.home" state.plugin_disabled
               then None
                 else
                   match
                     Tui_screens.update_notification_of_state
                       ~remote:state.screens.update_remote
                       state.screens.update_state
                   with
                   | Some notification -> (
                       match
                         Tui_feature.update_notification_text notification
                       with
                       | None -> None
                       | Some text ->
                           let lines =
                             render_lines ~color:false ~width:w ~height:h
                               state
                           in
                           let rec find i = function
                             | [] -> None
                             | line :: rest ->
                                 if
                                   let lt = String.length text in
                                   let rec contains j =
                                     j + lt <= String.length line
                                     && (String.sub line j lt = text
                                         || contains (j + 1))
                                   in
                                   contains 0
                                 then Some i
                                 else find (i + 1) rest
                           in
                           (match find 0 lines with
                            | Some row when row = y -> Some notification
                            | _ -> None))
                   | None -> None
               in
               let copy_click =
                 if update_click <> None then None
                 else copy_icon_hit state ~x ~y
               in
               (* group summary onMouseUp toggle (group-view.tsx
                  disclosure): click an activity / exploration /
                  instructions / Thought summary row to flip it *)
               let thought_click =
                 if update_click <> None || copy_click <> None then None
                 else
                   let layout = layout_of ~width:w state in
                   let strip = if layout.tabs_horizontal then 1 else 0 in
                   let _, _, _, offset = transcript_metrics state in
                   let history_row = offset + (y - strip) - 1 in
                   let tui = tui state in
                   let rows =
                     Tui_message.group_summary_rows ~color:false
                       ~theme:tui.Tui.theme
                       ?model_name:
                         (if tui.Tui.model_label <> "" then
                            Some tui.Tui.model_label
                          else None)
                       ~thinking:
                         (if tui.Tui.thinking_show then Tui_message.Show
                          else Hide)
                       ~tps:tui.Tui.tps_show
                       ~verbosity:
                         (Tui_message.verbosity_of_string tui.Tui.session_verbosity)
                       ~grouping:
                         (if tui.Tui.session_grouping_auto then
                            Tui_message.Grouping_auto
                          else Tui_message.Grouping_none)
                       ~markdown:
                         (if tui.Tui.session_markdown_source then Tui_message.Source
                          else Tui_message.Rendered)
                       ~expanded_groups:state.live.expanded_reasoning_groups
                       ~frame:state.live.frame
                       ~diff_view:(diff_view_of_setting state)
                       ~diff_wrap:(diff_wrap_of_setting state)
                       ~width:(transcript_inner_width state)
                       (Session.history tui.Tui.session)
                   in
                   List.find_opt (fun (_, row) -> row = history_row) rows
                   |> Option.map fst
               in
               match copy_click with
               | Some message -> (
                   let text =
                     match message with
                     | Message.Assistant m ->
                         m.content
                         |> List.filter_map (function
                              | Message.Text t -> Some t.text
                              | _ -> None)
                         |> String.concat "\n" |> String.trim
                     | _ -> ""
                   in
                   if text = "" then
                     ( show_toast state
                         (Tui_screens.toast_make
                            ~variant:Tui_screens.Toast_error
                            "No text content found in last assistant message"),
                       Continue )
                   else
                     ( {
                         state with
                         copy_icon_copied =
                           Some (Message.id message, now +. 2.0);
                         text_selection = None;
                       },
                       Copy_selection text ))
               | None -> (
               match thought_click with
               | Some key ->
                   let groups = state.live.expanded_reasoning_groups in
                   let groups =
                     if List.mem key groups then
                       List.filter (fun k -> k <> key) groups
                     else key :: groups
                   in
                   ( {
                       state with
                       live =
                         {
                           state.live with
                           expanded_reasoning_groups = groups;
                         };
                     },
                     Continue )
               | None -> (
               match update_click with
               | Some notification ->
                   if notification.remote then
                     ({ state with update_dismissed = true }, Continue)
                   else if notification.kind = `Installed then (state, Exit)
                   else dispatch_command state "opencode.update"
               | None -> (
               (* clickedLink: plain left click on a URL opens it
                  (app.tsx onMouseUp, before copy-on-select) *)
               match
                 Tui_notty.link_at_lines
                   (render_lines ~color:false ~width:w ~height:h state)
                   ~x ~y
               with
               | Some url -> (state, Open_url url)
               | None -> (
                   match
                     Tui_pixel.toast_box ~theme ~width:w
                       state.toast_queue
                   with
                   | Some (tx, ty, tw, th)
                     when x >= tx && x < tx + tw && y >= ty
                          && y < ty + th ->
                       let queue, action =
                         Tui_screens.toast_activate
                           ~now_ms:(now *. 1000.0) state.toast_queue
                       in
                       let state =
                         {
                           state with
                           toast_queue = queue;
                           toast_hovered = false;
                         }
                       in
                       (match action with
                        | Some label -> (state, Toast_action label)
                        | None -> (state, Continue))
                   | _ -> (state, Continue))))))))
           | _ -> (
           (* toast hover pauses, click activates (ui/toast.tsx) *)
           match Tui_pixel.toast_box ~theme ~width:w state.toast_queue with
           | Some (tx, ty, tw, th)
             when x >= tx && x < tx + tw && y >= ty && y < ty + th -> (
               let state =
                 {
                   state with
                   toast_hovered = true;
                   toast_queue =
                     Tui_screens.toast_pause
                       ~now_ms:(now *. 1000.0) state.toast_queue;
                 }
               in
               match kind with
               | `Release ->
                   let queue, action =
                     Tui_screens.toast_activate
                       ~now_ms:(now *. 1000.0) state.toast_queue
                   in
                   let state =
                     { state with toast_queue = queue; toast_hovered = false }
                   in
                   (match action with
                    | Some label -> (state, Toast_action label)
                    | None -> (state, Continue))
               | _ -> (state, Continue))
           | _ ->
               ( {
                   state with
                   toast_hovered = false;
                   toast_queue =
                     Tui_screens.toast_resume
                       ~now_ms:(now *. 1000.0) state.toast_queue;
                 },
                 Continue )))))
  | `Paste `Start ->
      let app = state.live.app in
      ( { state with
          live = { state.live with app = { app with pasting = true } };
          paste_buffer = "";
        },
        Continue )
  | `Paste `End ->
      let app = state.live.app in
      let state =
        {
          state with
          live = { state.live with app = { app with pasting = false } };
        }
      in
      let text = state.paste_buffer in
      let state = { state with paste_buffer = "" } in
      if text = "" then (state, Continue)
      else if awaiting_visible_permission state then
        (* prompt is replaced by the footer: paste lands in
           the reject message, never the hidden composer *)
        ( { state with live = Tui_live.permission_paste state.live text },
          Continue )
      else if visible_form state <> None then
        (* the form presenter accumulates its own paste *)
        (state, Continue)
      else
        (match (state.connect_view, state.panel, state.dialog) with
         | Some view, _, _ ->
             step_connect_view state view (Tui_dialog.Char text)
         | None, Some ((Rename | Secret | Btw_prompt | Worktree_name | Open_new_worktree), _), _ ->
             let cursor =
               max 0
                 (min state.rename_cursor
                    (String.length state.rename_text))
             in
             let text =
               String.map
                 (fun c -> if c = '\n' || c = '\r' then ' ' else c)
                 text
             in
             ( {
                 state with
                 rename_text =
                   String.sub state.rename_text 0 cursor ^ text
                   ^ String.sub state.rename_text cursor
                       (String.length state.rename_text - cursor);
                 rename_cursor = cursor + String.length text;
               },
               Continue )
         | None, Some _, _ -> (state, Continue)
         | None, None, Some (kind, dialog) ->
             let dialog, _ =
               Tui_dialog.step dialog (Tui_dialog.Char text)
             in
             ({ state with dialog = Some (kind, dialog); panel = None; footer_hover = None }, Continue)
         | None, None, None -> step_input state (Tui_input.Paste text))
  | `Key _ as event ->
      if
        state.tab_menu <> None
        && (match event with
            | `Key (`Escape, _) -> true
            | `Key (`ASCII 'c', mods) -> Tui_notty.has_mod mods `Ctrl
            | _ -> false)
      then ({ state with tab_menu = None }, Continue)
      else if
        location_unavailable state <> None
        && state.dialog = None && state.panel = None
        && state.connect_view = None
        && visible_form state = None
        && not (awaiting_visible_permission state)
        && tab_key_of_event event = None
      then
        (* location-missing.tsx replaces the prompt: Enter /
           Choose directory is the only action, typing never
           reaches the composer *)
        if Tui_notty.is_return event then
          ( open_dialog
              {
                state with
                workspace_recovery = true;
                screens =
                  {
                    state.screens with
                    workspace_project_id =
                      (tui state).Tui.session.projectID;
                    workspace_current_directory =
                      location_unavailable state;
                  };
              }
              Workspaces,
            Continue )
        else (state, Continue)
      else if
        (* util/selection.ts handleSelectionKey: Ctrl+C copies in
           manual mode, clears in select mode; Escape clears *)
        state.text_selection <> None
        &&
        match event with
        | `Key (`ASCII 'c', mods) -> Tui_notty.has_mod mods `Ctrl
        | `Key (`Escape, _) -> true
        | _ -> false
      then
        match event with
        | `Key (`ASCII 'c', _)
          when not (copy_on_select_enabled state) ->
            let text =
              selection_copy_text state
                (Option.get state.text_selection)
            in
            if text = "" then
              ({ state with text_selection = None }, Continue)
            else
              ( show_toast state
                  (Tui_screens.toast_make
                     ~variant:Tui_screens.Toast_info
                     "Copied to clipboard"),
                Copy_selection text )
        | _ -> ({ state with text_selection = None }, Continue)
      else if state.live.app.pasting then
        (* bracketed paste: literal text, no keybinding meaning *)
        let text =
          if Tui_notty.is_return event || Tui_notty.is_newline event then
            Some "\n"
          else Tui_notty.text_of_event event
        in
        (match text with
         | Some text ->
             ({ state with paste_buffer = state.paste_buffer ^ text }, Continue)
         | None -> (state, Continue))
      else if
        (* Ctrl+Insert copies the composer selection (2.6.1
           #72119); previously the key fell through to Other and
           did nothing on Linux/Windows terminals *)
        (match event with
         | `Key (`Insert, mods) -> Tui_notty.has_mod mods `Ctrl
         | _ -> false)
        && state.dialog = None && state.panel = None
      then
        (match Tui_input.selected_text state.input with
         | "" -> (state, Continue)
         | text -> (state, Copy_selection text))
      else if tab_key_of_event event <> None then
        (* session tab bindings are global-mode (app.tsx):
           they switch tabs under a dialog, permission footer,
           form or terminal pane alike *)
        step_tabs_key state (Option.get (tab_key_of_event event))
      else if
        state.terminal_active && state.panel = None && state.dialog = None
        && state.connect_view = None
      then
        (* terminal-pane.tsx key intercept: every key goes to
           the pty except the leader layer (ctrl+x t/up closes) *)
        if leader_pending state then
          let app = state.live.app in
          let state =
            {
              state with
              live =
                {
                  state.live with
                  app = { app with leader = Tui_dialog.Idle };
                };
            }
          in
          match Tui_notty.text_of_event event with
          | Some "t" -> (close_terminal_pane state, Continue)
          | _ -> (
              match event with
              | `Key (`Arrow `Up, _) ->
                  (close_terminal_pane state, Continue)
              | _ ->
                  ( state,
                    Terminal_input
                      ("\024" ^ Tui_feature.key_to_bytes event) ))
        else if Tui_notty.is_ctrl 'x' event then
          let app = state.live.app in
          ( {
              state with
              live =
                {
                  state.live with
                  app =
                    {
                      app with
                      leader =
                        Tui_dialog.Leader_pending
                          (now
                          +. (float_of_int
                                state.screens.leader_timeout_ms
                              /. 1000.));
                    };
                };
            },
            Continue )
        else
          let bytes =
            if Tui_notty.is_return event then "\r"
            else Tui_feature.key_to_bytes event
          in
          if bytes = "" then (state, Continue)
          else (state, Terminal_input bytes)
      else if
        awaiting_visible_permission state
        && state.dialog = None && state.panel = None
        && state.connect_view = None
        && not (form_navigation_key state event)
      then
        let live, action = Tui_live.step_term_event ~now state.live event in
        let state = { state with live } in
        (match action with
         | Tui_live.Permission_reply reply ->
             ( { state with permission_owner = None },
               Permission_reply reply )
         | Tui_live.Exit -> (state, Exit)
         | _ -> (state, Continue))
      else if state.connect_view <> None then
        match state.connect_view with
        | Some view ->
            step_connect_view state view
              (Tui_notty.dialog_key_of_event event)
        | None -> (state, Continue)
      else
        match state.panel with
        | Some (kind, _) -> (
            let key = Tui_notty.dialog_key_of_event event in
            match kind with
            | Help -> (
                match Tui_dialogs.help_step key with
                | `Close -> (close_dialog state, Continue)
                | `Continue -> (state, Continue))
            | Debug -> (
                match
                  Tui_dialogs.debug_step ~new_designs:(new_designs state)
                    state.debug_copied key
                with
                | `Close -> (close_dialog state, Continue)
                | `Copy _ ->
                    let state =
                      show_toast
                        { state with debug_copied = true }
                        (Tui_screens.toast_make
                           ~variant:Tui_screens.Toast_info
                           Tui_dialogs.debug_copied_toast)
                    in
                    ( open_panel state Debug,
                      Debug_copy
                        (Tui_dialogs.debug_copy_text state.debug_entries) )
                | `Continue -> (state, Continue))
            | (Rename | Secret | Btw_prompt | Worktree_name | Open_new_worktree) as panel_kind -> (
                match key with
                | Tui_dialog.Ctrl_c when state.rename_text <> "" ->
                    (* ui/dialog.tsx: ctrl+c clears editor text first *)
                    ( open_panel
                        { state with rename_text = ""; rename_cursor = 0 }
                        panel_kind,
                      Continue )
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    if panel_kind = Open_new_worktree then
                      (* cancelCreation: back to the worktrees view *)
                      ( open_dialog
                          { state with rename_text = ""; rename_cursor = 0 }
                          Open,
                        Continue )
                    else
                      (close_dialog { state with rename_text = "" }, Continue)
                | Tui_dialog.Enter -> (
                    if panel_kind = Open_new_worktree then
                      let name = String.trim state.rename_text in
                      ( close_dialog
                          {
                            state with
                            rename_text = "";
                            rename_cursor = 0;
                            open_view_project = None;
                            open_snapshot = None;
                          },
                        Open_new_worktree
                          ( Option.value state.open_view_project ~default:"",
                            if name = "" then None else Some name ) )
                    else if panel_kind = Worktree_name then
                      (* dialog-worktree-name.tsx onConfirm:
                         slugify(value) || Slug.create() *)
                      let slug = Worktree.slugify state.rename_text in
                      ( close_dialog
                          { state with rename_text = ""; rename_cursor = 0 },
                        Workspace_selected
                          (Worktree.New
                             (if slug = "" then Worktree.slug_create ()
                              else slug)) )
                    else if panel_kind = Btw_prompt then
                      let question = String.trim state.rename_text in
                      if question = "" then
                        (* btw.tsx: empty confirm closes, no command *)
                        ( close_dialog
                            { state with rename_text = ""; rename_cursor = 0 },
                          Continue )
                      else
                        ( open_btw
                            { state with rename_text = ""; rename_cursor = 0 }
                            ~question ~answer:"",
                          Command ("btw:" ^ question) )
                    else if panel_kind = Secret then
                      if state.rename_text = "" then (state, Continue)
                      else
                        ( close_dialog { state with rename_text = "" },
                          Secret_submit (state.secret_name, state.rename_text) )
                    else
                    match Tui_effects.rename_submit state.rename_text with
                    | Tui_effects.Rename_noop -> (state, Continue)
                    | Rename_submit title ->
                        let session_id =
                          Option.value state.rename_target
                            ~default:(Session.id (tui state).Tui.session)
                        in
                        let sessions =
                          List.map
                            (fun (entry : Tui_dialog.session_entry) ->
                              if entry.id = session_id then
                                { entry with title }
                              else entry)
                            state.sessions
                        in
                        ( close_dialog
                            {
                              state with
                              sessions;
                              rename_target = None;
                              rename_text = "";
                            },
                          Rename_submit (session_id, title) ))
                | Tui_dialog.Tab when panel_kind = Worktree_name ->
                    (* dialog.worktree.generate (tab): fill a
                       random slug *)
                    let slug = Worktree.slug_create () in
                    ( open_panel
                        {
                          state with
                          rename_text = slug;
                          rename_cursor = String.length slug;
                        }
                        panel_kind,
                      Continue )
                | Tui_dialog.Backspace ->
                    let cursor =
                      max 0 (min state.rename_cursor
                               (String.length state.rename_text))
                    in
                    let before =
                      Tui_dialog.drop_last_char
                        (String.sub state.rename_text 0 cursor)
                    in
                    let text =
                      before
                      ^ String.sub state.rename_text cursor
                          (String.length state.rename_text - cursor)
                    in
                    ( open_panel
                        {
                          state with
                          rename_text = text;
                          rename_cursor = String.length before;
                        }
                        panel_kind,
                      Continue )
                | Tui_dialog.Left ->
                    let before =
                      Tui_dialog.drop_last_char
                        (String.sub state.rename_text 0
                           (max 0
                              (min state.rename_cursor
                                 (String.length state.rename_text))))
                    in
                    ( { state with rename_cursor = String.length before },
                      Continue )
                | Tui_dialog.Right ->
                    let cursor =
                      max 0 (min state.rename_cursor
                               (String.length state.rename_text))
                    in
                    let rest =
                      String.sub state.rename_text cursor
                        (String.length state.rename_text - cursor)
                    in
                    let step =
                      if rest = "" then 0
                      else
                        let head = Tui.truncate 1 rest in
                        if head = "" then 1 else String.length head
                    in
                    ( { state with rename_cursor = cursor + step },
                      Continue )
                | Tui_dialog.Home ->
                    ({ state with rename_cursor = 0 }, Continue)
                | Tui_dialog.End ->
                    ( {
                        state with
                        rename_cursor = String.length state.rename_text;
                      },
                      Continue )
                | Tui_dialog.Char text ->
                    let cursor =
                      max 0 (min state.rename_cursor
                               (String.length state.rename_text))
                    in
                    let text' =
                      String.sub state.rename_text 0 cursor ^ text
                      ^ String.sub state.rename_text cursor
                          (String.length state.rename_text - cursor)
                    in
                    ( open_panel
                        {
                          state with
                          rename_text = text';
                          rename_cursor = cursor + String.length text;
                        }
                        panel_kind,
                      Continue )
                | _ -> (state, Continue))
            | Go_upsell -> (
                (* modal layer: return confirm, left/up/shift+tab
                   previous, right/down/tab next (wraps) *)
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Enter ->
                    go_upsell_run state state.go_selected
                | Tui_dialog.Left | Tui_dialog.Up ->
                    ( open_panel
                        {
                          state with
                          go_selected =
                            go_upsell_step_selected state.go_selected
                              (-1);
                        }
                        Go_upsell,
                      Continue )
                | Tui_dialog.Right | Tui_dialog.Down ->
                    ( open_panel
                        {
                          state with
                          go_selected =
                            go_upsell_step_selected state.go_selected 1;
                        }
                        Go_upsell,
                      Continue )
                | Tui_dialog.Tab ->
                    let by =
                      if Tui_notty.is_shift_tab event then -1 else 1
                    in
                    ( open_panel
                        {
                          state with
                          go_selected =
                            go_upsell_step_selected state.go_selected by;
                        }
                        Go_upsell,
                      Continue )
                | _ -> (state, Continue))
            | Go_upsell_connect -> (
                match (key, state.go_attempt) with
                | (Tui_dialog.Escape | Tui_dialog.Ctrl_c), _ ->
                    (close_dialog state, Go_connect_cancel)
                | Tui_dialog.Char "c", Some attempt ->
                    ( state,
                      Go_connect_copy (go_connect_copy_value attempt) )
                | Tui_dialog.Enter, Some attempt when new_designs state
                  ->
                    (state, Go_connect_open attempt.go_url)
                | Tui_dialog.Char "o", Some attempt
                  when not (new_designs state) ->
                    (state, Go_connect_open attempt.go_url)
                | _ -> (state, Continue))
            | Btw -> (
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Char "c" ->
                    ( open_panel { state with btw_copied = true } Btw,
                      Btw_copy state.btw_answer )
                | _ ->
                    panel_scroll state Btw
                      ~total:
                        (List.length
                           (String.split_on_char '\n' state.btw_answer))
                      ~max_height:
                        (Tui_screens.btw_max_height
                           ~terminal_height:(height state))
                      ~vim_keys:true key)
            | Goal_panel -> (
                let status =
                  Option.map
                    (fun goal -> goal.Tui_screens.goal_status)
                    state.goal_view
                in
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Char "p"
                  when status = Some Tui_screens.Goal_active ->
                    (state, Goal_command "pause")
                | Tui_dialog.Char "r"
                  when status = Some Tui_screens.Goal_paused ->
                    (state, Goal_command "resume")
                | Tui_dialog.Char "x" when status <> None ->
                    (close_dialog state, Goal_command "clear")
                | _ ->
                    let total =
                      match state.goal_view with
                      | Some goal ->
                          List.length
                            (String.split_on_char '\n'
                               goal.goal_objective)
                          + 2
                      | None -> 0
                    in
                    panel_scroll state Goal_panel ~total
                      ~max_height:
                        (Tui_screens.goal_max_height
                           ~terminal_height:(height state))
                      ~vim_keys:true key)
            | Execute_panel -> (
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Char "c" | Tui_dialog.Char "o" -> (
                    match state.execute_view with
                    | None -> (state, Continue)
                    | Some view ->
                        let kind, value =
                          if key = Tui_dialog.Char "c" then
                            ( Tui_screens.Execute_copy_code,
                              view.execute_code )
                          else
                            ( Tui_screens.Execute_copy_output,
                              view.execute_output )
                        in
                        (match value with
                         | Some value when value <> "" ->
                             ( open_panel
                                 { state with execute_copied = Some kind }
                                 Execute_panel,
                               Execute_copy (kind, value) )
                         | _ -> (state, Continue)))
                | _ ->
                    let total =
                      match state.execute_view with
                      | Some view ->
                          let lines = function
                            | None -> 0
                            | Some text ->
                                List.length
                                  (String.split_on_char '\n' text)
                          in
                          lines view.execute_code
                          + lines view.execute_output + 5
                      | None -> 0
                    in
                    panel_scroll state Execute_panel ~total
                      ~max_height:
                        (Tui_screens.execute_max_height
                           ~terminal_height:(height state))
                      ~vim_keys:false key)
            | Alert -> (
                match key with
                | Tui_dialog.Enter ->
                    (close_dialog state, Alert_confirm)
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | _ -> (state, Continue))
            | Export_options -> (
                let options = state.export_options in
                if new_designs state then
                  match key with
                  | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                      (close_dialog state, Continue)
                  | Tui_dialog.Char "c" ->
                      (close_dialog state, Export_confirm (options, "copy"))
                  | Tui_dialog.Enter ->
                      ( close_dialog state,
                        Export_confirm (options, "export") )
                  | Tui_dialog.Up | Tui_dialog.Ctrl_p ->
                      ( open_panel
                          {
                            state with
                            export_row =
                              cycle_in (export_rows options)
                                state.export_row (-1);
                          }
                          Export_options,
                        Continue )
                  | Tui_dialog.Down | Tui_dialog.Ctrl_n ->
                      ( open_panel
                          {
                            state with
                            export_row =
                              cycle_in (export_rows options)
                                state.export_row 1;
                          }
                          Export_options,
                        Continue )
                  | Tui_dialog.Left | Tui_dialog.Right
                  | Tui_dialog.Char " " ->
                      let options =
                        export_change options state.export_row
                      in
                      (* format switch swaps thinking/tools for
                         sanitize: keep the row if it still exists *)
                      let row =
                        if List.mem state.export_row (export_rows options)
                        then state.export_row
                        else "format"
                      in
                      ( open_panel
                          {
                            state with
                            export_options = options;
                            export_row = row;
                          }
                          Export_options,
                        Continue )
                  | _ -> (state, Continue)
                else
                  match key with
                  | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                      (close_dialog state, Continue)
                  | Tui_dialog.Tab ->
                      let by =
                        if Tui_notty.is_shift_tab event then -1 else 1
                      in
                      ( open_panel
                          {
                            state with
                            export_options =
                              {
                                options with
                                export_active =
                                  cycle_in (export_legacy_order options)
                                    options.export_active by;
                              };
                          }
                          Export_options,
                        Continue )
                  | Tui_dialog.Enter -> (
                      match options.export_active with
                      | "markdown" | "json" ->
                          ( open_panel
                              {
                                state with
                                export_options =
                                  {
                                    options with
                                    export_format =
                                      (if
                                         options.export_active
                                         = "markdown"
                                       then Tui_screens.Export_markdown
                                       else Tui_screens.Export_json);
                                  };
                              }
                              Export_options,
                            Continue )
                      | "thinking" | "tools" | "sanitize" ->
                          ( open_panel
                              {
                                state with
                                export_options =
                                  export_change options
                                    options.export_active;
                              }
                              Export_options,
                            Continue )
                      | ("copy" | "export") as action ->
                          ( close_dialog state,
                            Export_confirm (options, action) )
                      | _ -> (state, Continue))
                  | _ -> (state, Continue))
            | Export_result -> (
                match key with
                | Tui_dialog.Enter ->
                    (close_dialog state, Export_result_close)
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Export_result_close)
                | Tui_dialog.Char "c" when new_designs state ->
                    ( open_panel { state with export_copied = true }
                        Export_result,
                      Export_result_copy state.export_path )
                | _ -> (state, Continue))
            | Workspace_changes -> (
                let choose choice =
                  (close_dialog state, Workspace_changes_choice choice)
                in
                if new_designs state then
                  let confirm_key =
                    snd state.workspace_changes_confirm
                  in
                  match key with
                  | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                      (close_dialog state, Workspace_changes_cancel)
                  | Tui_dialog.Enter when confirm_key = "enter" ->
                      choose "yes"
                  | Tui_dialog.Char c when c = confirm_key ->
                      choose "yes"
                  | _ -> (state, Continue)
                else
                  match key with
                  | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                      (close_dialog state, Workspace_changes_cancel)
                  | Tui_dialog.Enter ->
                      choose state.workspace_changes_active
                  | Tui_dialog.Left ->
                      ( open_panel
                          { state with workspace_changes_active = "no" }
                          Workspace_changes,
                        Continue )
                  | Tui_dialog.Right ->
                      ( open_panel
                          { state with workspace_changes_active = "yes" }
                          Workspace_changes,
                        Continue )
                  | _ -> (state, Continue))
            | Status | Usage | Usage_model | Mcp_detail | Pair -> (
                (* dialog-status/pair/usage: esc/ctrl+c only *)
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | _ -> (state, Continue))
            | Highlights -> (
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c | Tui_dialog.Enter ->
                    (close_dialog state, Continue)
                | _ ->
                    let total =
                      List.length
                        (Tui_screens.highlights_lines
                           ~width:(max 1 (width state - 8))
                           state.screens.highlights_items)
                    in
                    let max_height =
                      Tui_screens.highlights_max_height
                        ~terminal_height:(height state)
                    in
                    (match
                       Tui_screens.scroll_step ~page:max_height
                         ~vim_keys:true state.screen_scroll total max_height
                         key
                     with
                     | Some offset ->
                         ( open_panel
                             { state with screen_scroll = offset } Highlights,
                           Continue )
                     | None -> (state, Continue)))
            | Update -> (
                let update_state = state.screens.update_state in
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Enter -> (
                    match
                      Tui_screens.update_confirm update_state
                        state.update_active
                    with
                    | Tui_screens.Update_none -> (state, Continue)
                    | Tui_screens.Update_skip as action ->
                        (close_dialog state, Update_action action)
                    | action -> (state, Update_action action))
                | Tui_dialog.Left ->
                    ( open_panel
                        {
                          state with
                          update_active =
                            Tui_screens.update_move update_state
                              state.update_active (-1);
                        }
                        Update,
                      Continue )
                | Tui_dialog.Right ->
                    ( open_panel
                        {
                          state with
                          update_active =
                            Tui_screens.update_move update_state
                              state.update_active 1;
                        }
                        Update,
                      Continue )
                | Tui_dialog.Tab ->
                    (* dialog-update.tsx: tab/shift+tab cycle buttons *)
                    ( open_panel
                        {
                          state with
                          update_active =
                            Tui_screens.update_move update_state
                              state.update_active
                              (if Tui_notty.is_shift_tab event then -1
                               else 1);
                        }
                        Update,
                      Continue )
                | _ -> (state, Continue))
            | Image_preview -> (
                if not state.media_viewer then
                  (* DialogImagePreview: left/right only; the
                     dialog shell closes on esc/ctrl+c *)
                  match key with
                  | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                      (close_dialog state, Continue)
                  | Tui_dialog.Left ->
                      ( open_panel
                          {
                            state with
                            image_index =
                              Tui_screens.image_move
                                ~count:(List.length state.screens.images)
                                state.image_index (-1);
                          }
                          Image_preview,
                        Continue )
                  | Tui_dialog.Right ->
                      ( open_panel
                          {
                            state with
                            image_index =
                              Tui_screens.image_move
                                ~count:(List.length state.screens.images)
                                state.image_index 1;
                          }
                          Image_preview,
                        Continue )
                  | _ -> (state, Continue)
                else
                  (* component/media/viewer.tsx modal layer *)
                  let item =
                    List.nth_opt state.media_items state.image_index
                  in
                  let playable =
                    match item with
                    | Some item -> Tui_screens.media_is_playable item
                    | None -> false
                  in
                  let shift =
                    match event with
                    | `Key (`Arrow _, mods) ->
                        Tui_notty.has_mod mods `Shift
                    | _ -> false
                  in
                  let flash state message =
                    {
                      state with
                      media_osd = Some (message, now +. 1.2);
                    }
                  in
                  let keep state = (open_panel state Image_preview, Continue) in
                  let go direction =
                    let count = List.length state.media_items in
                    if count < 2 then (state, Continue)
                    else
                      keep
                        {
                          state with
                          image_index =
                            Tui_screens.image_move ~count state.image_index
                              direction;
                          media_position = 0.;
                          media_playing = true;
                          media_zoom = 1.;
                          media_osd = None;
                        }
                  in
                  let seek target message =
                    if not playable then (state, Continue)
                    else
                      let target =
                        max 0.
                          (if state.media_duration > 0. then
                             min state.media_duration target
                           else target)
                      in
                      keep
                        (flash
                           { state with media_position = target }
                           message)
                  in
                  let arrow dx dy =
                    if state.media_keys && dy <> 0 then
                      keep
                        {
                          state with
                          media_keys_scroll =
                            max 0 (state.media_keys_scroll + dy);
                        }
                    else if
                      match item with
                      | Some item ->
                          item.kind = Tui_screens.Media_image
                          && state.media_zoom <= 1.
                      | None -> true
                    then (state, Continue)
                    else if
                      match item with
                      | Some item -> item.kind = Tui_screens.Media_image
                      | None -> false
                    then (state, Continue) (* pan: no crop surface *)
                    else if dx <> 0 then
                      seek
                        (state.media_position +. (float_of_int dx *. 5.))
                        (if dx > 0 then "+5s" else "−5s")
                    else if not playable then (state, Continue)
                    else
                      let volume =
                        Float.round
                          (max 0.
                             (min 1.
                                (state.media_volume
                                -. (float_of_int dy *. 0.1)))
                          *. 10.)
                        /. 10.
                      in
                      keep
                        (flash
                           { state with media_volume = volume }
                           (Printf.sprintf "Volume %d%%"
                              (int_of_float (volume *. 100.))))
                  in
                  match key with
                  | Tui_dialog.Escape | Tui_dialog.Ctrl_c
                  | Tui_dialog.Char "q" ->
                      if state.media_keys || state.media_info then
                        keep
                          {
                            state with
                            media_keys = false;
                            media_info = false;
                          }
                      else
                        ( { (close_dialog state) with media_viewer = false },
                          Continue )
                  | Tui_dialog.Left when shift -> arrow (-1) 0
                  | Tui_dialog.Right when shift -> arrow 1 0
                  | Tui_dialog.Up when shift -> arrow 0 (-1)
                  | Tui_dialog.Down when shift -> arrow 0 1
                  | Tui_dialog.Left | Tui_dialog.Page_up
                  | Tui_dialog.Char "[" ->
                      go (-1)
                  | Tui_dialog.Right | Tui_dialog.Page_down
                  | Tui_dialog.Char "]" ->
                      go 1
                  | Tui_dialog.Up -> arrow 0 (-1)
                  | Tui_dialog.Down -> arrow 0 1
                  | Tui_dialog.Char " " ->
                      if not playable then (state, Continue)
                      else
                        keep
                          {
                            state with
                            media_playing = not state.media_playing;
                            media_position =
                              (if
                                 (not state.media_playing)
                                 && state.media_duration > 0.
                                 && state.media_position
                                    >= state.media_duration
                               then 0.
                               else state.media_position);
                          }
                  | Tui_dialog.Char "." ->
                      if not playable then (state, Continue)
                      else
                        seek
                          (state.media_position +. (1. /. 30.))
                          "Next frame"
                        |> fun (state, action) ->
                        ( { state with media_playing = false }, action )
                  | Tui_dialog.Char "," ->
                      if not playable then (state, Continue)
                      else
                        seek
                          (state.media_position -. (1. /. 30.))
                          "Previous frame"
                        |> fun (state, action) ->
                        ( { state with media_playing = false }, action )
                  | Tui_dialog.Char digit
                    when String.length digit = 1
                         && digit.[0] >= '0' && digit.[0] <= '9' ->
                      let n = Char.code digit.[0] - Char.code '0' in
                      if not playable then (state, Continue)
                      else
                        keep
                          {
                            state with
                            media_position =
                              state.media_duration *. float_of_int n /. 10.;
                          }
                  | Tui_dialog.Char "m" ->
                      let muted = not state.media_muted in
                      keep
                        (flash
                           { state with media_muted = muted }
                           (if muted then "Muted"
                            else
                              Printf.sprintf "Volume %d%%"
                                (int_of_float (state.media_volume *. 100.))))
                  | Tui_dialog.Char "l" ->
                      let loop = not state.media_loop in
                      keep
                        (flash
                           { state with media_loop = loop }
                           (if loop then "Loop on" else "Loop off"))
                  | Tui_dialog.Char ("+" | "=") ->
                      let zoom = min 32. (state.media_zoom *. 1.5) in
                      keep
                        (flash
                           { state with media_zoom = zoom }
                           (Printf.sprintf "Zoom %d%%"
                              (int_of_float (zoom *. 100.))))
                  | Tui_dialog.Char "-" ->
                      let zoom = max 1. (state.media_zoom /. 1.5) in
                      keep
                        (flash
                           { state with media_zoom = zoom }
                           (if zoom <= 1. then "Fit"
                            else
                              Printf.sprintf "Zoom %d%%"
                                (int_of_float (zoom *. 100.))))
                  | Tui_dialog.Char "r" ->
                      keep
                        (flash { state with media_zoom = 1. } "Fit")
                  | Tui_dialog.Char "f" ->
                      (* fit -> fill -> actual cycle, approximated
                         by the zoom ladder the cell stage shows *)
                      let zoom, label =
                        if state.media_zoom <= 1. then (1.5, "Fill")
                        else if state.media_zoom < 3. then
                          (3., "Actual size")
                        else (1., "Fit")
                      in
                      keep (flash { state with media_zoom = zoom } label)
                  | Tui_dialog.Char "i" ->
                      keep { state with media_info = not state.media_info }
                  | Tui_dialog.Char "c" -> (
                      match Option.bind item Tui_screens.media_path with
                      | Some path -> (state, Copy_selection path)
                      | None -> keep (flash state "No file to copy"))
                  | Tui_dialog.Char "?" ->
                      keep
                        {
                          state with
                          media_keys = not state.media_keys;
                          media_keys_scroll = 0;
                        }
                  | Tui_dialog.Char "p" -> media_to_pip state
                  | _ -> (state, Continue))
            | Shell_output -> (
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | (Tui_dialog.Char "c" | Tui_dialog.Char "o")
                  when new_designs state -> (
                    match state.screens.shell_view with
                    | None -> (state, Continue)
                    | Some view ->
                        let kind, value =
                          if key = Tui_dialog.Char "c" then
                            ( Tui_screens.Shell_copy_command,
                              view.Tui_screens.shell_command )
                          else
                            ( Tui_screens.Shell_copy_output,
                              Tui_screens.shell_text
                                (Option.value view.Tui_screens.shell_output
                                   ~default:"") )
                        in
                        if value = "" then (state, Continue)
                        else
                          ( open_panel
                              { state with shell_copied = Some kind }
                              Shell_output,
                            Shell_copy (kind, value) ))
                | _ ->
                    let total =
                      match state.screens.shell_view with
                      | Some view ->
                          List.length
                            (String.split_on_char '\n'
                               (Tui_screens.shell_text
                                  (Option.value view.Tui_screens.shell_output
                                     ~default:"")))
                      | None -> 0
                    in
                    let max_height =
                      Tui_screens.shell_height
                        ~terminal_height:(height state)
                    in
                    (match
                       Tui_screens.scroll_step ~page:max_height
                         ~vim_keys:false state.screen_scroll total max_height
                         key
                     with
                     | Some offset ->
                         ( open_panel
                             { state with screen_scroll = offset }
                             Shell_output,
                           Continue )
                     | None -> (state, Continue)))
            | Compact -> (
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Enter ->
                    (close_dialog state, Command "session.compact")
                | _ -> (state, Continue))
            | Terminal -> (
                (* composer terminals tab: up/k previous, down/j
                   next, return select (entries then + New) *)
                let count = List.length state.terminal_entries + 1 in
                match key with
                | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                    (close_dialog state, Continue)
                | Tui_dialog.Up | Tui_dialog.Char "k" ->
                    ( open_panel
                        {
                          state with
                          screen_scroll =
                            max 0 (state.screen_scroll - 1);
                        }
                        Terminal,
                      Continue )
                | Tui_dialog.Down | Tui_dialog.Char "j" ->
                    ( open_panel
                        {
                          state with
                          screen_scroll =
                            min (count - 1) (state.screen_scroll + 1);
                        }
                        Terminal,
                      Continue )
                | Tui_dialog.Enter -> (
                    match
                      if state.screen_scroll < 0 then None
                      else
                        List.nth_opt state.terminal_entries
                          state.screen_scroll
                    with
                    | Some (id, _) ->
                        ( close_dialog state,
                          Command ("session.terminal:" ^ id) )
                    | None ->
                        (close_dialog state, Command "session.terminal"))
                | _ -> (state, Continue))
            | Diff -> (
                (* diff-viewer.tsx commands + config/keybind.ts
                   diff.* bindings *)
                let body, file_anchors, hunk_anchors =
                  diff_body ~width:(width state) state
                in
                let total = List.length body in
                let view = max 1 (height state - 1) in
                let max_scroll = max 0 (total - view) in
                let clamp_scroll n = max 0 (min n max_scroll) in
                let files = state.screens.diff_files in
                let tree = Tui_feature.build_file_tree files in
                let rows =
                  Tui_feature.flatten_file_tree
                    ~expanded:state.diff_expanded tree
                in
                let ordered =
                  Tui_feature.ordered_patch_file_indexes rows
                in
                let current_file =
                  match state.diff_selected with
                  | Some index -> Some index
                  | None ->
                      file_anchors
                      |> List.filter (fun (_, line) ->
                             line <= state.diff_scroll + 1)
                      |> List.rev
                      |> List.find_map (fun (index, _) -> Some index)
                      |> fun found ->
                      (match found with
                       | Some _ -> found
                       | None -> List.nth_opt ordered 0)
                in
                let scroll_to_file index =
                  match List.assoc_opt index file_anchors with
                  | Some line ->
                      {
                        state with
                        diff_selected = Some index;
                        diff_scroll =
                          clamp_scroll (if line > 0 then line - 1 else 0);
                        diff_hunk = None;
                        diff_expanded =
                          List.sort_uniq compare
                            (state.diff_expanded
                            @ Tui_feature.file_parent_directories tree index);
                      }
                  | None -> { state with diff_selected = Some index }
                in
                let clear_selection state =
                  {
                    state with
                    diff_hunk = None;
                    diff_selected =
                      (if state.diff_single then state.diff_selected
                       else None);
                  }
                in
                let reopen state = open_panel state Diff in
                match key with
                | _ when bound state "diff.close" event && not state.diff_g_pending ->
                    (close_dialog state, Continue)
                | Tui_dialog.Ctrl_c -> (close_dialog state, Continue)
                | _ when bound state "diff.help" event ->
                    (reopen { state with diff_help = not state.diff_help },
                     Continue)
                | _ when state.diff_help -> (state, Continue)
                | _
                  when (bound state "diff.next_file" event
                        || bound state "diff.previous_file" event)
                       && (match event with
                           | `Key (`Arrow _, _) -> true
                           | _ -> false) ->
                    let offset =
                      if bound state "diff.next_file" event then 1 else -1
                    in
                    (match
                       Tui_feature.move_patch_file_index ordered current_file
                         offset
                     with
                     | None -> (state, Continue)
                     | Some index ->
                         if state.diff_single then
                           ( reopen
                               {
                                 state with
                                 diff_selected = Some index;
                                 diff_scroll = 0;
                                 diff_hunk = None;
                               },
                             Continue )
                         else (reopen (scroll_to_file index), Continue))
                | _ when bound state "diff.down" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll = clamp_scroll (state.diff_scroll + 1);
                          diff_g_pending = false;
                        },
                      Continue )
                | _ when bound state "diff.up" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll = clamp_scroll (state.diff_scroll - 1);
                          diff_g_pending = false;
                        },
                      Continue )
                | _ when bound state "diff.page.down" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll = clamp_scroll (state.diff_scroll + view);
                        },
                      Continue )
                | _ when bound state "diff.page.up" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll = clamp_scroll (state.diff_scroll - view);
                        },
                      Continue )
                | _ when bound state "diff.half_page.down" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll =
                            clamp_scroll
                              (state.diff_scroll + max 1 (view / 2));
                        },
                      Continue )
                | _ when bound state "diff.half_page.up" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll =
                            clamp_scroll
                              (state.diff_scroll - max 1 (view / 2));
                        },
                      Continue )
                | _ when bound state "diff.first" event ->
                    ( reopen
                        { (clear_selection state) with diff_scroll = 0 },
                      Continue )
                | _ when bound state "diff.last" event ->
                    ( reopen
                        {
                          (clear_selection state) with
                          diff_scroll = max_scroll;
                        },
                      Continue )
                | Tui_dialog.Char "g"
                  when List.mem "gg"
                         (Tui_keybind.keys_for state.screens.keybinds
                            "diff.first") ->
                    if state.diff_g_pending then
                      ( reopen
                          {
                            (clear_selection state) with
                            diff_scroll = 0;
                            diff_g_pending = false;
                          },
                        Continue )
                    else
                      (reopen { state with diff_g_pending = true }, Continue)
                | _ when bound state "diff.next_hunk" event
                         || bound state "diff.previous_hunk" event ->
                    let offset =
                      if bound state "diff.next_hunk" event then 1 else -1
                    in
                    (match
                       Tui_feature.jump_hunk ~anchors:hunk_anchors
                         ~selected:state.diff_hunk
                         ~scroll_top:state.diff_scroll offset
                     with
                     | None -> (state, Continue)
                     | Some (file_index, hunk_index, line) ->
                         let scroll = clamp_scroll (max 0 (line - 2)) in
                         ( reopen
                             {
                               state with
                               diff_selected = Some file_index;
                               diff_scroll = scroll;
                               diff_hunk =
                                 Some (file_index, hunk_index, scroll);
                               diff_expanded =
                                 List.sort_uniq compare
                                   (state.diff_expanded
                                   @ Tui_feature.file_parent_directories tree
                                       file_index);
                             },
                           Continue ))
                | _ when bound state "diff.next_file" event
                         || bound state "diff.previous_file" event ->
                    let offset =
                      if bound state "diff.next_file" event then 1 else -1
                    in
                    (match
                       Tui_feature.move_patch_file_index ordered current_file
                         offset
                     with
                     | None -> (state, Continue)
                     | Some index ->
                         if state.diff_single then
                           ( reopen
                               {
                                 state with
                                 diff_selected = Some index;
                                 diff_scroll = 0;
                                 diff_hunk = None;
                               },
                             Continue )
                         else (reopen (scroll_to_file index), Continue))
                | _ when bound state "diff.mark_reviewed" event -> (
                    match current_file with
                    | None -> (state, Continue)
                    | Some index -> (
                        match
                          (if index < 0 then None
                           else List.nth_opt files index)
                        with
                        | None -> (state, Continue)
                        | Some file ->
                            let reviewed =
                              List.mem file.file state.diff_reviewed
                            in
                            let next_reviewed =
                              if reviewed then
                                List.filter
                                  (fun name -> name <> file.file)
                                  state.diff_reviewed
                              else file.file :: state.diff_reviewed
                            in
                            let state =
                              {
                                state with
                                diff_reviewed = next_reviewed;
                                diff_hunk = None;
                              }
                            in
                            if state.diff_single && not reviewed then
                              match
                                Tui_feature.move_patch_file_index ordered
                                  (Some index) 1
                              with
                              | Some next when next <> index ->
                                  ( reopen
                                      {
                                        state with
                                        diff_selected = Some next;
                                        diff_scroll = 0;
                                      },
                                    Continue )
                              | _ ->
                                  ( reopen
                                      { state with diff_selected = Some index },
                                    Continue )
                            else
                              ( reopen
                                  { state with diff_selected = Some index },
                                Continue )))
                | _ when bound state "diff.toggle_file_tree" event ->
                    if width state < 110 then (state, Continue)
                    else
                      ( reopen { state with diff_tree = not state.diff_tree },
                        Continue )
                | _ when bound state "diff.single_patch" event ->
                    if state.diff_single then
                      ( reopen
                          { state with diff_single = false; diff_hunk = None },
                        Continue )
                    else
                      ( reopen
                          {
                            state with
                            diff_single = true;
                            diff_selected = current_file;
                            diff_scroll = 0;
                            diff_hunk = None;
                          },
                        Continue )
                | _ when bound state "diff.switch_source" event ->
                    (open_dialog state Diff_source, Continue)
                | _ when bound state "diff.toggle_view" event ->
                    if width state < 100 then (state, Continue)
                    else
                      ( reopen
                          {
                            state with
                            diff_view =
                              (if state.diff_view = "split" then "unified"
                               else "split");
                            diff_hunk = None;
                          },
                        Continue )
                | _ when bound state "diff.toggle_fullscreen" event -> (state, Continue)
                | Tui_dialog.Left | Tui_dialog.Right -> (
                    (* file tree directory toggle for the selected
                       file's parent chain *)
                    match current_file with
                    | None -> (state, Continue)
                    | Some index ->
                        let parents =
                          Tui_feature.file_parent_directories tree index
                        in
                        (match List.rev parents with
                         | parent :: _ ->
                             ( reopen
                                 {
                                   state with
                                   diff_expanded =
                                     Tui_feature.toggle_directory tree
                                       state.diff_expanded (Some parent);
                                 },
                               Continue )
                         | [] -> (state, Continue)))
                | _ -> (state, Continue))
            | Plugins -> (
                (* plugins.tsx: DialogSelect + ctrl+a internal,
                   return toggle, space error, ctrl+u update,
                   ctrl+r check *)
                let entries = visible_plugin_entries state in
                let count = List.length entries in
                let selected =
                  max 0 (min state.plugin_selected (max 0 (count - 1)))
                in
                let focused = List.nth_opt entries selected in
                let reopen state = open_panel state Plugins in
                match state.plugin_detail with
                | Some _ -> (
                    match key with
                    | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                        (* DialogErrorDetails onBack: back to the
                           large Plugins dialog *)
                        ( open_plugins_dialog
                            ~selected:state.plugin_selected
                            { state with plugin_detail = None },
                          Continue )
                    | _ -> (state, Continue))
                | None -> (
                    match key with
                    | Tui_dialog.Escape | Tui_dialog.Ctrl_c ->
                        (close_dialog state, Continue)
                    | _ when bound state "dialog.select.next" event ->
                        ( reopen
                            {
                              state with
                              plugin_selected =
                                min (max 0 (count - 1)) (selected + 1);
                            },
                          Continue )
                    | _ when bound state "dialog.select.prev" event ->
                        ( reopen
                            {
                              state with
                              plugin_selected = max 0 (selected - 1);
                            },
                          Continue )
                    | _ when bound state "dialog.select.page_down" event ->
                        ( reopen
                            {
                              state with
                              plugin_selected =
                                min (max 0 (count - 1)) (selected + 10);
                            },
                          Continue )
                    | _ when bound state "dialog.select.page_up" event ->
                        ( reopen
                            {
                              state with
                              plugin_selected = max 0 (selected - 10);
                            },
                          Continue )
                    | _ when bound state "dialog.select.home" event ->
                        (reopen { state with plugin_selected = 0 }, Continue)
                    | _ when bound state "dialog.select.end" event ->
                        ( reopen
                            {
                              state with
                              plugin_selected = max 0 (count - 1);
                            },
                          Continue )
                    | _ when Tui_notty.is_ctrl 'a' event ->
                        ( reopen
                            {
                              state with
                              plugin_show_internal =
                                not state.plugin_show_internal;
                              plugin_selected = 0;
                            },
                          Continue )
                    | _ when bound state "dialog.plugins.check" event ->
                        if state.plugin_checking then (state, Continue)
                        else
                          ( reopen { state with plugin_checking = true },
                            Command "dialog.plugins.check" )
                    | _ when bound state "dialog.plugins.update" event -> (
                        match focused with
                        | Some entry when Tui_feature.plugin_updatable entry ->
                            ( reopen
                                {
                                  state with
                                  plugin_updating =
                                    entry.key :: state.plugin_updating;
                                },
                              Command
                                ("dialog.plugins.update:"
                                ^ Option.value entry.package_target
                                    ~default:"") )
                        | _ -> (state, Continue))
                    | _ when bound state "dialog.plugins.error" event -> (
                        match focused with
                        | Some entry when entry.error <> None ->
                            ( open_plugin_detail state entry selected,
                              Continue )
                        | _ -> (state, Continue))
                    | _ when bound state "plugins.toggle" event -> (
                        match focused with
                        | Some entry
                          when entry.runtime = `Tui && entry.id <> None ->
                            let id = Option.get entry.id in
                            let disabled =
                              if List.mem id state.plugin_disabled then
                                List.filter (fun x -> x <> id)
                                  state.plugin_disabled
                              else id :: state.plugin_disabled
                            in
                            ( reopen
                                { state with plugin_disabled = disabled },
                              Command ("plugins.toggle:" ^ id) )
                        | Some entry when entry.error <> None ->
                            ( open_plugin_detail state entry selected,
                              Continue )
                        | _ -> (state, Continue))
                    | _ -> (state, Continue)))
            | Stats -> (
                match key with
                | Tui_dialog.Escape -> (close_dialog state, Continue)
                | Tui_dialog.Ctrl_c -> (state, Exit)
                | _ ->
                    let total =
                      List.length
                        (stats_panel_lines ~width:(width state)
                           ~height:100000 state)
                    in
                    (match
                       Tui_screens.scroll_step ~page:(height state)
                         ~vim_keys:true state.screen_scroll total
                         (height state) key
                     with
                     | Some offset ->
                         ( open_panel
                             { state with screen_scroll = offset } Stats,
                           Continue )
                     | None -> (state, Continue)))
            | Error_details -> (
                match key with
                | Tui_dialog.Escape when state.plugin_detail <> None ->
                    ( open_plugins_dialog ~selected:state.plugin_selected
                        { state with plugin_detail = None },
                      Continue )
                | Tui_dialog.Escape ->
                    (close_dialog state, Error_back)
                | Tui_dialog.Ctrl_c -> (close_dialog state, Continue)
                | Tui_dialog.Char "c" -> (
                    match state.screens.error_details with
                    | None -> (state, Continue)
                    | Some details ->
                        ( open_panel
                             { state with error_copied = true } Error_details,
                          Error_copy
                            (Tui_screens.error_details_text details) ))
                | Tui_dialog.Char "i" -> (
                    match state.screens.error_details with
                    | None -> (state, Continue)
                    | Some details ->
                        ( close_dialog state,
                          Error_investigate
                            (Tui_screens.error_details_prompt details) ))
                | _ ->
                    let total =
                      match state.screens.error_details with
                      | Some details ->
                          List.length
                            (String.split_on_char '\n' details.error)
                      | None -> 0
                    in
                    (match
                       Tui_screens.scroll_step ~page:20 ~vim_keys:false
                         state.screen_scroll total
                         Tui_screens.error_max_height key
                     with
                     | Some offset ->
                         ( open_panel
                             { state with screen_scroll = offset }
                             Error_details,
                           Continue )
                     | None -> (state, Continue))))
        | None -> (
        match state.dialog with
        | Some (Settings, dialog)
          when Tui_notty.dialog_key_of_event event = Tui_dialog.Left ->
            change_setting state dialog (-1)
        | Some (Settings, dialog)
          when Tui_notty.dialog_key_of_event event = Tui_dialog.Right ->
            change_setting state dialog 1
        | Some (Open, dialog)
          when state.open_view_project = None
               && Tui_notty.dialog_key_of_event event = Tui_dialog.Right -> (
            (* dialog-open.tsx right: show project worktrees
               (git projects only), snapshot for back *)
            match Tui_dialog.selected_option dialog with
            | Some item -> (
                match Tui_screens.open_decode_target item.Tui_dialog.value with
                | Some
                    (Tui_screens.Open_project
                       { directory; project_id = Some project_id }) ->
                    let state =
                      {
                        state with
                        open_view_project = Some project_id;
                        open_snapshot =
                          Some (dialog.Tui_dialog.filter, Some item.value);
                      }
                    in
                    let state = open_dialog state Open in
                    (* focus the canonical row like restore() *)
                    let state =
                      match state.dialog with
                      | Some (Open, rebuilt) ->
                          let target =
                            Tui_screens.open_encode_target
                              (Tui_screens.Open_project
                                 { directory; project_id = None })
                          in
                          let options =
                            Tui_dialog.visible_options rebuilt
                          in
                          let rec find i = function
                            | [] -> rebuilt.Tui_dialog.selected
                            | (o : Tui_dialog.item) :: rest ->
                                if o.value = target then i
                                else find (i + 1) rest
                          in
                          {
                            state with
                            dialog =
                              Some
                                ( Open,
                                  {
                                    rebuilt with
                                    Tui_dialog.selected = find 0 options;
                                    navigated = true;
                                  } );
                          }
                      | _ -> state
                    in
                    (state, Continue)
                | _ -> (state, Continue))
            | None -> (state, Continue))
        | Some (Open, _dialog)
          when state.open_view_project <> None
               && (Tui_notty.dialog_key_of_event event = Tui_dialog.Left
                   || Tui_notty.dialog_key_of_event event
                      = Tui_dialog.Escape) ->
            (* left / onCancel: back to projects, restore snapshot *)
            let snapshot = state.open_snapshot in
            let state =
              open_dialog
                { state with open_view_project = None; open_snapshot = None }
                Open
            in
            let state =
              match (snapshot, state.dialog) with
              | Some (filter, selected), Some (Open, rebuilt) ->
                  let rebuilt = { rebuilt with Tui_dialog.filter } in
                  let options = Tui_dialog.visible_options rebuilt in
                  let rec find i = function
                    | [] -> rebuilt.Tui_dialog.selected
                    | (o : Tui_dialog.item) :: rest ->
                        if Some o.value = selected then i
                        else find (i + 1) rest
                  in
                  {
                    state with
                    dialog =
                      Some
                        ( Open,
                          {
                            rebuilt with
                            Tui_dialog.selected = find 0 options;
                            navigated = true;
                          } );
                  }
              | _ -> state
            in
            (state, Continue)
        | Some (Open, _dialog)
          when state.open_view_project <> None
               && Tui_notty.is_ctrl 'n' event ->
            (* ctrl+n: new worktree prompt *)
            ( open_panel
                { state with rename_text = ""; rename_cursor = 0 }
                Open_new_worktree,
              Continue )
        | Some (Mcps, dialog)
          when Tui_notty.dialog_key_of_event event = Tui_dialog.Char " " ->
            (* dialog.mcp.toggle = space *)
            (match Tui_dialog.selected_option dialog with
             | None -> (state, Continue)
             | Some item ->
                 let name = item.Tui_dialog.value in
                 (match
                    Tui_effects.mcp_toggle ~loading:state.mcp_loading
                      state.mcp_servers name
                  with
                  | Tui_effects.Mcp_sign_in integration ->
                      (state, Mcp_sign_in integration)
                  | Mcp_busy | Mcp_unknown -> (state, Continue)
                  | Mcp_connect _ | Mcp_disconnect _ ->
                      let state =
                        {
                          state with
                          mcp_loading = name :: state.mcp_loading;
                        }
                      in
                      (reopen_dialog state Mcps, Mcp_toggle name)))
        | Some (Queued_prompts, dialog)
          when bound state "queued_prompt.delete" event
               || bound state "queued_prompt.undo" event -> (
            (* openQueuedPrompts actions: delete cancels, undo
               restores the prompt into the input; the dialog
               clears when the last queued prompt goes *)
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item -> (
                match int_of_string_opt item.Tui_dialog.value with
                | None -> (state, Continue)
                | Some index -> (
                    match List.nth_opt state.queued index with
                    | None -> (state, Continue)
                    | Some entry ->
                        let undo =
                          bound state "queued_prompt.undo" event
                        in
                        if
                          undo && state.input.mode = Tui_input.Shell
                          && state.input.text <> ""
                        then
                          ( show_toast state
                              (Tui_screens.toast_make
                                 ~variant:Tui_screens.Toast_error
                                 "Leave shell mode before undoing a \
                                  queued prompt"),
                            Continue )
                        else begin
                          !pending_update_hook
                            entry.pending_session_id entry.pending_id
                            `Cancel;
                          let queued =
                            state.queued
                            |> List.mapi (fun i e -> (i, e))
                            |> List.filter (fun (i, _) -> i <> index)
                            |> List.map snd
                          in
                          let state = { state with queued } in
                          let state =
                            if undo then
                              sync_input
                                {
                                  state with
                                  input =
                                    {
                                      (Tui_input.create
                                         ~width:state.input.width ())
                                      with
                                      text = entry.pending_text;
                                      cursor =
                                        String.length entry.pending_text;
                                      files = entry.pending_files;
                                    };
                                }
                            else state
                          in
                          if queued_for_current state = [] then
                            (close_dialog state, Continue)
                          else
                            (reopen_dialog state Queued_prompts, Continue)
                        end)))
        | Some (Stash, dialog) when Tui_notty.is_ctrl 'd' event -> (
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item -> (
                match
                  Tui_screens.stash_delete_step
                    ~to_delete:state.stash_to_delete item.Tui_dialog.value
                with
                | Tui_screens.Stash_arm id ->
                    ( reopen_dialog { state with stash_to_delete = Some id }
                        Stash,
                      Continue )
                | Tui_screens.Stash_delete_now id ->
                    let entries =
                      List.filter
                        (fun entry -> entry.Tui_screens.stash_id <> id)
                        state.screens.stash_entries
                    in
                    ( reopen_dialog
                        {
                          state with
                          stash_to_delete = None;
                          screens =
                            { state.screens with stash_entries = entries };
                        }
                        Stash,
                      Stash_delete id )))
        | Some (Plugins_list, dialog) when Tui_notty.is_ctrl 'a' event ->
            (* plugins.tsx ctrl+a binding: toggle internal *)
            ( rebuild_plugins_dialog
                {
                  state with
                  plugin_show_internal = not state.plugin_show_internal;
                }
                dialog,
              Continue )
        | Some (Plugins_list, dialog)
          when bound state "dialog.plugins.check" event ->
            if
              state.plugin_checking
              || not
                   (List.exists
                      (fun (e : Tui_feature.plugin_entry) ->
                        e.runtime = `Server && e.package_target <> None)
                      (plugin_entries state))
            then (state, Continue)
            else
              ( rebuild_plugins_dialog
                  { state with plugin_checking = true } dialog,
                Command "dialog.plugins.check" )
        | Some (Plugins_list, dialog)
          when bound state "dialog.plugins.update" event -> (
            match focused_plugin_entry state dialog with
            | Some entry when Tui_feature.plugin_updatable entry ->
                ( rebuild_plugins_dialog
                    {
                      state with
                      plugin_updating =
                        entry.key :: state.plugin_updating;
                    }
                    dialog,
                  Command
                    ("dialog.plugins.update:"
                    ^ Option.value entry.package_target ~default:"") )
            | _ -> (state, Continue))
        | Some (Plugins_list, dialog)
          when bound state "dialog.plugins.error" event -> (
            (* space: view error action, TUI entries (server
               errors open on enter) *)
            match focused_plugin_entry state dialog with
            | Some entry
              when entry.error <> None && entry.runtime = `Tui ->
                let index =
                  let rec find i = function
                    | [] -> 0
                    | (e : Tui_feature.plugin_entry) :: _
                      when e.key = entry.key -> i
                    | _ :: rest -> find (i + 1) rest
                  in
                  find 0 (visible_plugin_entries state)
                in
                (open_plugin_detail state entry index, Continue)
            | _ -> (state, Continue))
        | Some (Sessions, _dialog) when Tui_notty.is_ctrl 'a' event ->
            let all_projects = not state.session_all_projects in
            ( rebuild_sessions_dialog
                {
                  state with
                  session_all_projects = all_projects;
                  session_to_delete = None;
                },
              Session_all_projects all_projects )
        | Some (Sessions, dialog)
          when bound state "session.delete" event -> (
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item ->
                if state.session_to_delete <> Some item.value then
                  ( rebuild_sessions_dialog
                      { state with session_to_delete = Some item.value },
                    Continue )
                else
                  let sessions =
                    List.filter
                      (fun (entry : Tui_dialog.session_entry) ->
                        entry.id <> item.value)
                      state.sessions
                  in
                  let pinned =
                    List.filter (fun id -> id <> item.value)
                      state.session_pinned
                  in
                  ( rebuild_sessions_dialog
                      {
                        state with
                        sessions;
                        session_pinned = pinned;
                        session_to_delete = None;
                      },
                    Session_delete item.value ))
        | Some (Sessions, dialog)
          when (not state.session_tabs_enabled)
               && bound state "session.pin.toggle" event -> (
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item ->
                let pinned =
                  if List.mem item.value state.session_pinned then
                    List.filter (fun id -> id <> item.value)
                      state.session_pinned
                  else state.session_pinned @ [ item.value ]
                in
                ( rebuild_sessions_dialog
                    {
                      state with
                      session_pinned = pinned;
                      session_to_delete = None;
                    },
                  Session_pin_toggle item.value ))
        | Some (Sessions, dialog)
          when bound state "session.rename" event -> (
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item ->
                let title =
                  match
                    List.find_opt
                      (fun (entry : Tui_dialog.session_entry) ->
                        entry.id = item.value)
                      state.sessions
                  with
                  | Some entry -> entry.title
                  | None -> item.title
                in
                ( open_panel
                    {
                      state with
                      rename_target = Some item.value;
                      rename_text = title;
                      rename_cursor = String.length title;
                      session_to_delete = None;
                    }
                    Rename,
                  Continue ))
        | Some (Models, _dialog)
          when bound state "model.dialog.provider" event ->
            dispatch_command state "provider.connect"
        | Some (Models, dialog)
          when bound state "model.dialog.favorite" event -> (
            (* dialog-model.tsx footer action ctrl+f toggleFavorite *)
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item ->
                (state, Command ("model.favorite:" ^ item.Tui_dialog.value)))
        | Some (Workspaces, dialog) when Tui_notty.is_ctrl 'd' event -> (
            match Tui_dialog.selected_option dialog with
            | None -> (state, Continue)
            | Some item -> (
                match Tui_screens.workspace_decode item.Tui_dialog.value with
                | None -> (state, Continue)
                | Some selection -> (
                    match
                      Worktree.dialog_remove_step
                        ~roots:state.screens.workspace_roots
                        ~to_delete:state.workspace_to_delete
                        ~removing:state.workspace_removing selection
                    with
                    | Worktree.Arm_confirmation directory ->
                        ( reopen_dialog
                            {
                              state with
                              workspace_to_delete = Some directory;
                            }
                            Workspaces,
                          Continue )
                    | Worktree.Remove_now { directory; force = _ } ->
                        ( reopen_dialog
                            {
                              state with
                              workspace_to_delete = None;
                              workspace_removing = Some directory;
                            }
                            Workspaces,
                          Workspace_delete directory )
                    | Worktree.Ignore -> (state, Continue))))
        | Some (Workspaces, _) when Tui_notty.is_ctrl 'a' event ->
            ( open_panel
                { state with rename_text = ""; rename_cursor = 0 }
                Worktree_name,
              Continue )
        | Some (Workspaces, _) when Tui_notty.is_ctrl 'r' event ->
            (state, Workspace_refresh)
        | Some (Workspaces, dialog)
          when event = `Key (`ASCII 'm', [ `Ctrl ]) -> (
            match Tui_dialog.selected_option dialog with
            | Some item -> (
                match Tui_screens.workspace_decode item.Tui_dialog.value with
                | Some
                    (Worktree.Directory { directory; subdirectory = _ }) ->
                    (close_dialog state, Workspace_move directory)
                | _ -> (state, Continue))
            | None -> (state, Continue))
        | Some (Experiments, dialog)
          when Tui_notty.dialog_key_of_event event = Tui_dialog.Left
               || Tui_notty.dialog_key_of_event event = Tui_dialog.Right
          -> (
            match Tui_dialog.selected_option dialog with
            | Some item -> select_dialog state Experiments item.Tui_dialog.value
            | None -> (state, Continue))
        | Some (_kind, _dialog)
          when (match plugin_command_for_key state event with
                | Some command ->
                    (command : Tui_dialog.command).layer_priority > 0
                | None -> false) -> (
            match plugin_command_for_key state event with
            | Some command -> dispatch_command state command.id
            | None -> (state, Continue))
        | Some (kind, dialog) -> (
            let _dialog_filter_before = dialog.Tui_dialog.filter in
            let dialog, action =
              Tui_dialog.step_bound state.screens.keybinds
                (event_key_string event) dialog
                (Tui_notty.dialog_key_of_event event)
            in
            let dialog =
              Tui_dialog.sync_scroll ~width:(width state)
                ~height:(height state) dialog
            in
            match action with
            | Tui_dialog.Continue ->
                (* DiffBaseDialog onFilter: skipFilter; the search
                   signal debounces 150ms before vcs.branch.list
                   re-runs, previous results stay until it lands *)
                let state =
                  if kind = Diff_base then
                    {
                      state with
                      diff_base_due =
                        Some
                          ( Unix.gettimeofday () +. 0.15,
                            dialog.filter,
                            false );
                    }
                  else state
                in
                let state =
                  dialog_on_move
                    { state with dialog = Some (kind, dialog); panel = None; footer_hover = None }
                    kind dialog
                in
                let state =
                  if kind = Palette
                     && dialog.filter <> _dialog_filter_before
                  then rebuild_palette_dialog state
                  else if kind = Plugins_list then
                    rebuild_plugins_dialog state dialog
                  else if kind = Sessions then
                    (* search/scope rebuild; moving selection
                       disarms delete (dialog-session-list.tsx
                       onMove) *)
                    let selected =
                      match Tui_dialog.selected_option dialog with
                      | Some item -> Some item.value
                      | None -> None
                    in
                    rebuild_sessions_dialog
                      {
                        state with
                        session_search_due =
                          (if dialog.filter <> _dialog_filter_before
                           then
                             Some (Unix.gettimeofday () +. 0.15)
                           else state.session_search_due);
                        session_to_delete =
                          (if state.session_to_delete = selected then
                             state.session_to_delete
                           else None);
                      }
                  else state
                in
                if state.palette_lookup_pending then
                  match state.palette_lookup with
                  | Some (id, `Loading) ->
                      ( { state with palette_lookup_pending = false },
                        Palette_session_lookup id )
                  | _ ->
                      ({ state with palette_lookup_pending = false }, Continue)
                else (state, Continue)
            | Tui_dialog.Close ->
                let state =
                  if kind = Themes then
                    match dialog.Tui_dialog.current with
                    | Some initial ->
                        fst (set_theme state initial)
                    | None -> state
                  else state
                in
                if kind = Themes && state.themes_return_settings then
                  ( open_dialog
                      { state with themes_return_settings = false } Settings,
                    Continue )
                else (close_dialog state, Continue)
            | Tui_dialog.Select value -> select_dialog state kind value)
        | None ->
            if
              state.composer.open_
              && not (awaiting_visible_permission state)
              && visible_form state = None
            then
              let composer, action =
                Tui_sidebar.step_composer
                  (composer_with_live_jobs state)
                  (composer_key_of_event event)
              in
              let state = { state with composer } in
              (match action with
               | Tui_sidebar.Composer_continue -> (state, Continue)
               | Tui_sidebar.Close_composer -> (state, Continue)
               | Tui_sidebar.Select_entry (Tui_sidebar.Shell, index) -> (
                   (* shell-tab.tsx composer.shell.select (return):
                      dialog.replace(DialogShellOutput) for the
                      selected running shell *)
                   match
                     List.nth_opt
                       (Option.value
                          (List.assoc_opt Tui_sidebar.Shell
                             state.composer.entry_ids)
                          ~default:[])
                       index
                   with
                   | Some job_id -> (open_shell_output state job_id, Continue)
                   | None -> (state, Continue))
               | Tui_sidebar.Select_entry (tab, index) ->
                   (state, Composer_select (tab, index))
               | Tui_sidebar.Interrupt_entry (tab, index) ->
                   (state, Composer_interrupt (tab, index)))
            else if leader_pending state then
              (* leader layer: digits/w are tab bindings, the rest go
                 through the shared leader table; escape/backspace
                 clear the pending sequence, a miss is consumed,
                 expiry falls through to normal handling *)
              if
                match leader_deadline state with
                | Some deadline -> now >= deadline
                | None -> false
              then
                let app = state.live.app in
                step_term_event ~now
                  {
                    state with
                    live =
                      {
                        state.live with
                        app = { app with leader = Tui_dialog.Idle };
                      };
                  }
                  event
              else
              let text =
                match Tui_notty.text_of_event event with
                | Some _ as text -> text
                | None -> event_key_string event
              in
              let app = state.live.app in
              let state =
                {
                  state with
                  live =
                    {
                      state.live with
                      app = { app with leader = Tui_dialog.Idle };
                    };
                }
              in
              (match text with
               | Some ("escape" | "backspace") -> (state, Continue)
               | Some digit
                 when String.length digit = 1
                      && digit.[0] >= '0' && digit.[0] <= '9' ->
                   let n =
                     if digit = "0" then 10
                     else Char.code digit.[0] - Char.code '0'
                   in
                   step_tabs_key state (Tui_sidebar.Leader_digit n)
               | Some "w" -> step_tabs_key state Tui_sidebar.Leader_w
               | Some key -> (
                   match
                     List.find_opt
                       (fun (c : Tui_dialog.command) ->
                         c.shortcut = "<leader>" ^ key
                         || c.shortcut = "ctrl+x " ^ key)
                       state.commands
                   with
                   | Some command -> dispatch_command state command.id
                   | None -> (
                       match
                         (* Shared leader keys resolve by layer
                            enablement, not definition order:
                            <leader>q is session.queued_prompts
                            when prompts are queued, else app.exit
                            only while the prompt is empty
                            (app.tsx app.exit layer, routes/session
                            queued_prompts enabled guard); a
                            non-empty prompt swallows the key. *)
                         let commands =
                           Tui_keybind.leader_commands
                             state.screens.keybinds key
                         in
                         if
                           List.mem "session.queued_prompts" commands
                           && queued_for_current state <> []
                         then Some "session.queued_prompts"
                         else
                           List.find_opt
                             (fun command ->
                               command <> "session.queued_prompts"
                               && (command <> "app.exit"
                                  || state.input.text = ""))
                             commands
                       with
                       | Some command ->
                           (* prompt/index.tsx: prompt.images.view
                              shares <leader>i at priority 1; the
                              draft's attachments come first *)
                           let command =
                             if
                               command = "session.media.view"
                               && (if rich_media state then
                                     draft_media state <> []
                                   else draft_images state <> [])
                             then "prompt.images.view"
                             else command
                           in
                           dispatch_command state command
                       | None -> (state, Continue)))
               | None -> (state, Continue))
            else
              match tab_key_of_event event with
              | Some key -> step_tabs_key state key
              | None ->
                  (* Global bindings resolve through the keybind
                     registry (config/keybind.ts + tui config
                     keybinds override): session scroll, palette,
                     leader arm, agent cycle, app exit. Context
                     guards (autocomplete, empty input, running)
                     stay as in the original layers. *)
                  if
                    match plugin_command_for_key state event with
                    | Some command ->
                        (command : Tui_dialog.command).layer_priority > 0
                    | None -> false
                  then
                    match plugin_command_for_key state event with
                    | Some command -> dispatch_command state command.id
                    | None -> (state, Continue)
                  else if bound state "session.page.up" event then
                    dispatch_command state "session.page.up"
                  else if bound state "session.page.down" event then
                    dispatch_command state "session.page.down"
                  else if bound state "session.line.up" event then
                    dispatch_command state "session.line.up"
                  else if bound state "session.line.down" event then
                    dispatch_command state "session.line.down"
                  else if bound state "session.half.page.up" event then
                    dispatch_command state "session.half.page.up"
                  else if bound state "session.half.page.down" event then
                    dispatch_command state "session.half.page.down"
                  else if bound state "session.first" event then
                    dispatch_command state "session.first"
                  else if bound state "session.last" event then
                    dispatch_command state "session.last"
                  else if plugin_command_for_key state event <> None then
                    match plugin_command_for_key state event with
                    | Some command -> dispatch_command state command.id
                    | None -> (state, Continue)
                  else if
                    bound state "command.palette.show" event
                    && state.input.autocomplete = None
                  then (open_dialog state Palette, Continue)
                  else if
                    (match event_key_string event with
                     | Some key ->
                         Tui_keybind.is_leader_key state.screens.keybinds
                           key
                     | None -> false)
                  then
                    let app = state.live.app in
                    ( { state with
                        live =
                          {
                            state.live with
                            app =
                              {
                      app with
                      leader =
                        Tui_dialog.Leader_pending
                          (now
                          +. (float_of_int
                                state.screens.leader_timeout_ms
                              /. 1000.));
                    };
                          };
                      },
                      Continue )
                  else if
                    bound state "session.child.first" event
                    && Tui_input.expanded_text state.input = ""
                  then open_subagents_composer state
                  else if
                    bound state "session.parent" event
                    && Tui_input.expanded_text state.input = ""
                    && (tui state).Tui.session.Session.parentID <> None
                  then dispatch_command state "session.parent"
                  else if bound state "agent.cycle" event then
                    cycle_agent state
                  else if bound state "agent.cycle.reverse" event then
                    cycle_agent_dir state (-1)
                  else if bound state "variant.cycle" event then
                    cycle_variant state
                  else if bound state "model.cycle_recent" event then
                    dispatch_command state "model.cycle_recent"
                  else if bound state "model.cycle_recent_reverse" event
                  then dispatch_command state "model.cycle_recent_reverse"
                  else if bound state "model.cycle_favorite" event then
                    dispatch_command state "model.cycle_favorite"
                  else if bound state "model.cycle_favorite_reverse" event
                  then dispatch_command state "model.cycle_favorite_reverse"
                  else if bound state "session.messages_last_user" event
                  then dispatch_command state "session.messages_last_user"
                  else if bound state "terminal.suspend" event then
                    dispatch_command state "terminal.suspend"
                  else if bound state "open.menu" event then
                    dispatch_command state "open.menu"
                  else if
                    bound state "session.background" event
                    && state.input.autocomplete = None
                    && is_running state
                  then (state, Background)
                  else if
                    bound state "session.interrupt" event
                    && state.input.autocomplete = None
                    && state.input.mode = Tui_input.Normal
                    && is_running state
                  then
                    let live, action =
                      Tui_live.step_term_event ~now state.live event
                    in
                    let state = { state with live } in
                    (match action with
                     | Tui_live.Interrupt -> (state, Interrupt)
                     | _ -> (state, Continue))
                  else if
                    event = `Key (`Escape, [])
                    && state.input.autocomplete = None
                    && state.input.mode = Tui_input.Normal
                    && state.sidebar.visible
                  then
                    (* sidebar overlay close (routes/session) *)
                    let sidebar =
                      Tui_sidebar.step_sidebar ~total_width:(width state)
                        ~tabs_width:(layout state).tabs_width state.sidebar
                        Tui_sidebar.Escape
                    in
                    ({ state with sidebar }, Continue)
                  else if
                    bound state "app.exit" event
                    && state.input.text = ""
                    && state.input.mode = Tui_input.Normal
                  then (state, Exit)
                  else if bound state "prompt.paste" event then
                    (state, Paste_clipboard)
                  else step_input state (input_key_of_event event))

(* --- rendering --- *)

let connect_view_image state view =
  let width = width state and height = height state in
  let theme = (tui state).Tui.theme in
  let new_designs = new_designs state in
  (* backdrop rgba(0,0,0,150): pre-dim the base lines *)
  let base =
    Tui_notty.dim_image_of_lines ~default_bg:theme.background_base
      ~width ~height
      (render_lines ~width ~height
         {
           state with
           dialog = None;
           panel = None;
           connect_view = None;
           toast_queue = Tui_screens.toast_empty;
         })
  in
  match view with
  | Connect_accounts { dialog; _ } | Connect_methods { dialog; _ } ->
      Tui_pixel.select_image ~base ~new_designs ~theme ~width ~height
        ?footer_hovered:state.footer_hover dialog
  | Connect_key prompt ->
      Tui_pixel.connect_key_image ~base ~new_designs ~theme ~width
        ~height ~title:prompt.cp_title ?error:prompt.cp_error
        ~value:prompt.cp_text ~cursor:prompt.cp_cursor ()
  | Connect_oauth { title; attempt; message; _ } -> (
      match attempt with
      | None ->
          Tui_pixel.connect_oauth_view_image ~base ~new_designs ~theme
            ~width ~height ~title ~message ()
      | Some attempt ->
          Tui_pixel.connect_oauth_view_image ~base ~new_designs ~theme
            ~width ~height ~title ~url:attempt.url
            ~instructions:attempt.instructions ?notice:attempt.notice
            ~message ~copy_title:(Connect.copy_action_title attempt)
            ~can_copy:true ~can_open:true
            ?footer_hovered:state.footer_hover ())
  | Connect_oauth_code (prompt, attempt) ->
      Tui_pixel.connect_oauth_code_image ~base ~new_designs ~theme
        ~width ~height ~title:prompt.cp_title ~attempt
        ?error:prompt.cp_error ~value:prompt.cp_text
        ~cursor:prompt.cp_cursor ()
  | Connect_oauth_paste (prompt, attempt) ->
      Tui_pixel.connect_oauth_paste_image ~base ~new_designs ~theme
        ~width ~height ~title:prompt.cp_title ~attempt
        ?error:prompt.cp_error ~value:prompt.cp_text
        ~cursor:prompt.cp_cursor ()
  | Connect_command { title; output; message; _ } ->
      Tui_pixel.connect_command_view_image ~base ~new_designs ~theme
        ~width ~height ~title ~output ~message ()
  | Connect_rename_account { text; cursor; _ } ->
      Tui_pixel.connect_rename_image ~base ~new_designs ~theme ~width
        ~height ~value:text ~cursor ()
  | Connect_form form -> (
      match connect_form_current form with
      | None ->
          Tui_pixel.connect_oauth_view_image ~base ~new_designs ~theme
            ~width ~height ~title:form.cf_title
            ~message:Connect.connecting_external ()
      | Some field when form.cf_opening ->
          (* externalAnswer: OAuthView Opening link… until
             openUrl settles, then back to the select *)
          Tui_pixel.connect_oauth_view_image ~base ~new_designs ~theme
            ~width ~height
            ~title:
              (let label = form_field_label field in
               if label = "" then form.cf_title else label)
            ~message:Connect.opening_link ()
      | Some field ->
          let title = form_field_label field in
          (match connect_form_dialog state form field with
           | Some dialog ->
               Tui_pixel.connect_form_select_image ~base ~new_designs
                 ~theme ~width ~height
                 ?footer_hovered:state.footer_hover dialog
           | None ->
               if
                 field.field_type = "string" && field.options <> []
                 && field.custom
               then
                 let rows =
                   List.map
                     (fun (value, label) ->
                       ( label,
                         List.assoc_opt value field.option_descriptions ))
                     field.options
                 in
                 Tui_pixel.connect_string_choice_image ~base ~new_designs
                   ~theme ~width ~height ~title
                   ?description:field.description ~rows
                   ~selected:form.cf_selected ~editing:form.cf_editing
                   ~value:form.cf_text ~required:field.required
                   ?error:form.cf_error ()
               else if field.field_type = "multiselect" && form.cf_editing
               then
                 Tui_pixel.connect_form_text_image ~base ~new_designs
                   ~theme ~width ~height ~title:form.cf_title
                   ~placeholder:Connect.type_your_own_title
                   ~value:form.cf_text ~cursor:form.cf_cursor ()
               else
                 Tui_pixel.connect_form_text_image ~base ~new_designs ~theme
                 ~width ~height ~title
                 ?placeholder:
                   (if field.field_type = "string" then field.placeholder
                    else None)
                 ?description:field.description ?error:form.cf_error
                 ~value:form.cf_text ~cursor:form.cf_cursor ()))

let image_of_state state =
  let width = width state and height = height state in
  let theme = (tui state).Tui.theme in
  let base_lines st =
    Tui_notty.image_of_lines
      ~default_bg:(Tui_notty.notty_color theme.background_base)
      ~width ~height (render_lines ~width ~height st)
  in
  (* dialog/panel backdrop rgba(0,0,0,150): pre-dimmed base *)
  let dim_base_lines st =
    Tui_notty.dim_image_of_lines ~default_bg:theme.background_base
      ~width ~height (render_lines ~width ~height st)
  in
  let base () =
    dim_base_lines
      { state with panel = None; toast_queue = Tui_screens.toast_empty }
  in
  match state.connect_view with
  | Some view -> connect_view_image state view
  | None -> (
  match state.panel with
  | Some (Pair, _) ->
      Tui_pixel.pair_image ~base:(base ()) ~theme ~width ~height
        ~scroll:state.screen_scroll state.screens.pair_load
  | Some (Update, _) ->
      Tui_pixel.update_image ~base:(base ()) ~theme ~width ~height
        ~active:state.update_active state.screens.update_state
  | Some (Image_preview, _) ->
      (* media viewer zIndex 2500 < toast 2600 (ui/toast.tsx);
         pip zIndex 2000 draws under the viewer *)
      let viewer =
        if state.media_viewer then
          Tui_pixel.media_viewer_image
            ~new_designs:(new_designs state) ~theme ~width ~height
            ~index:state.image_index ~playing:state.media_playing
            ~position:state.media_position ~duration:state.media_duration
            ~muted:state.media_muted ~volume:state.media_volume
            ~loop:state.media_loop ~info:state.media_info
            ~keys:state.media_keys ~keys_scroll:state.media_keys_scroll
            ~osd:(Option.map fst state.media_osd) ~zoom:state.media_zoom
            state.media_items
        else
          Tui_pixel.image_preview_image ~base:(base ())
            ~new_designs:(new_designs state) ~theme ~width ~height
            ~failed:state.image_failed ~index:state.image_index
            state.screens.images
      in
      Tui_pixel.overlay_toast_image ~hovered:state.toast_hovered ~theme
        ~width ~height state.toast_queue viewer
  | Some (Help, _) ->
      Tui_pixel.help_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        (palette_shortcut state)
  | Some (Status, _) ->
      Tui_pixel.status_image ~base:(base ()) ~theme ~width ~height
        state.mcp_servers
  | Some (Debug, _) ->
      Tui_pixel.debug_image ~base:(base ()) ~theme ~width ~height
        ~copied:state.debug_copied state.debug_entries
  | Some (Usage, _) ->
      Tui_pixel.usage_view_image ~base:(base ()) ~theme ~width ~height
        state.usage_view
  | Some (Usage_model, _) -> (
      match state.usage_model with
      | Some detail ->
          Tui_pixel.usage_model_image ~base:(base ()) ~theme ~width
            ~height detail
      | None ->
          Tui_pixel.usage_image ~base:(base ()) ~theme ~width ~height [])
  | Some (Highlights, _) ->
      Tui_pixel.highlights_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~offset:state.screen_scroll
        ~version:state.screens.highlights_version
        state.screens.highlights_items
  | Some (Shell_output, _) -> (
      match state.screens.shell_view with
      | Some view ->
          Tui_pixel.shell_image ~base:(base ())
            ~new_designs:(new_designs state) ~theme ~width ~height
            ~offset:state.screen_scroll ~copied:state.shell_copied view
      | None ->
          Tui_pixel.panel_image ~base:(base ()) ~theme ~width ~height
            (Tui_dialogs.make_panel ~theme ~title:Tui_screens.shell_title
               [ Tui_screens.shell_loading ]))
  | Some (Error_details, _) -> (
      match state.screens.error_details with
      | Some details ->
          Tui_pixel.error_image ~base:(base ())
            ~new_designs:(new_designs state) ~theme ~width ~height
            ~offset:state.screen_scroll ~copied:state.error_copied details
      | None ->
          Tui_pixel.panel_image ~base:(base ()) ~theme ~width ~height
            (Tui_dialogs.make_panel ~theme ~title:"Error" []))
  | Some (Rename, _) ->
      Tui_pixel.prompt_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~title:Tui_dialogs.rename_title
        ~placeholder:Tui_dialogs.rename_placeholder
        ~value:state.rename_text ~cursor:state.rename_cursor ()
  | Some (Secret, _) ->
      Tui_pixel.prompt_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~title:("Provide " ^ state.secret_name)
        ~placeholder:"Secret value"
        ~value:(String.make (String.length state.rename_text) '*')
        ~cursor:state.rename_cursor ()
  | Some (Mcp_detail, panel) ->
      Tui_pixel.panel_image ~base:(base ()) ~theme ~width ~height panel
  | Some (Go_upsell, _) ->
      Tui_pixel.go_upsell_image ~base:(base ()) ~theme ~width ~height
        ~selected:state.go_selected ~elapsed_ms:(float_of_int state.live.frame *. 40.)
              ~animate:
                (match
                   state.settings_stored
                     (List.find
                        (fun (setting : Tui_dialogs.setting) ->
                          setting.path = [ "animations" ])
                        Tui_dialogs.settings)
                 with
                | Some (Tui_dialogs.SBool value) -> value
                | _ -> true) ()
  | Some (Go_upsell_connect, _) ->
      Tui_pixel.go_upsell_connect_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ?attempt:state.go_attempt ~title:state.go_connect_title ()
  | Some (Btw_prompt, _) ->
      Tui_pixel.prompt_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~title:Tui_screens.btw_title ~placeholder:"Ask anything"
        ~value:state.rename_text ~cursor:state.rename_cursor ()
  | Some (Worktree_name, _) ->
      Tui_pixel.prompt_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~title:Worktree.name_dialog_title
        ~placeholder:Worktree.name_dialog_placeholder
        ~value:state.rename_text ~cursor:state.rename_cursor ()
  | Some (Open_new_worktree, _) ->
      let project_name =
        match state.open_view_project with
        | Some project_id ->
            List.find_opt
              (fun (p : Tui_screens.open_project) ->
                p.project_id = Some project_id)
              state.screens.open_projects
            |> Option.fold ~none:None
                 ~some:(fun (p : Tui_screens.open_project) -> p.name)
        | None -> None
      in
      Tui_pixel.prompt_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~size:Tui_dialog.Large
        ~description:(fun ~width ->
          Tui_pixel.paragraph ~fg:theme.text_muted
            ~bg:theme.dialog_background_base ~width
            Tui_screens.open_new_worktree_description)
        ~title:(Tui_screens.open_new_worktree_title project_name)
        ~placeholder:Tui_screens.open_new_worktree_placeholder
        ~value:state.rename_text ~cursor:state.rename_cursor ()
  | Some (Btw, _) ->
      Tui_pixel.btw_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~offset:state.screen_scroll ~copied:state.btw_copied
        ~question:state.btw_question ~answer:state.btw_answer ()
  | Some (Goal_panel, _) -> (
      match state.goal_view with
      | Some goal ->
          Tui_pixel.goal_image ~base:(base ())
            ~new_designs:(new_designs state) ~theme ~width ~height
            ~offset:state.screen_scroll goal
      | None -> base ())
  | Some (Execute_panel, _) -> (
      match state.execute_view with
      | Some view ->
          Tui_pixel.execute_image ~base:(base ())
            ~new_designs:(new_designs state) ~theme ~width ~height
            ~offset:state.screen_scroll ~copied:state.execute_copied view
      | None -> base ())
  | Some (Alert, _) ->
      Tui_pixel.alert_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~title:state.alert_title ~message:state.alert_message ()
  | Some (Export_options, _) ->
      Tui_pixel.export_options_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        state.export_options
  | Some (Export_result, _) ->
      Tui_pixel.export_result_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ~copied:state.export_copied ~path:state.export_path ()
  | Some (Workspace_changes, _) ->
      Tui_pixel.workspace_file_changes_image ~base:(base ())
        ~new_designs:(new_designs state) ~theme ~width ~height
        ?title:state.workspace_changes_title
        ?message:state.workspace_changes_message
        ~confirm:state.workspace_changes_confirm
        ~active:state.workspace_changes_active
        ~offset:state.screen_scroll state.workspace_changes
  | Some ((Compact | Diff | Plugins | Stats | Terminal), _) ->
      base_lines state
  | None -> (
      match state.dialog with
      | Some (_, _) when state.text_selection <> None ->
          (* selection highlight lives in the line layer; the
             pixel select image has no reverse-video overlay *)
          base_lines state
      | Some (_, dialog) ->
          Tui_pixel.select_image ~new_designs:(new_designs state)
            ~base:
              (dim_base_lines
                 {
                   state with
                   dialog = None;
                   toast_queue = Tui_screens.toast_empty;
                 })
            ~theme ~width ~height ?footer_hovered:state.footer_hover
            dialog
      | None ->
          let base =
            base_lines { state with toast_queue = Tui_screens.toast_empty }
          in
          let base =
            if not state.screens.session_scrollbar then base
            else
              (* config session.scrollbar: transcript scrollbar at
                 the content column's right edge (paddingLeft 1,
                 viewport paddingRight 1), thumb bottom-anchored
                 like the sticky scrollbox *)
              let layout = layout_of ~width state in
              let total, view, _max_offset, offset =
                transcript_metrics state
              in
              if total <= view then base
              else
                Tui_pixel.overlay
                  ~x:(layout.tabs_width + layout.content_width - 1)
                  ~y:(if layout.tabs_horizontal then 1 else 0)
                  (Tui_pixel.scrollbar_image ~theme ~height:view ~total
                     ~view ~offset)
                  base
          in
          (* pip zIndex 2000: under dialogs (3000) and toast,
             over the session; it never takes keyboard focus *)
          let base =
            match state.pip_item with
            | None -> base
            | Some item ->
                let x, y, pip =
                  Tui_pixel.media_pip_image ~theme ~width ~height ~item
                    ~playing:state.pip_playing
                    ~position:state.pip_position
                    ~duration:state.pip_duration ~muted:state.pip_muted
                    ~loop:state.pip_loop ?moved:state.pip_moved ()
                in
                Tui_pixel.overlay ~x ~y pip base
          in
          Tui_pixel.overlay_toast_image ~hovered:state.toast_hovered
            ~theme ~width ~height state.toast_queue base))

(* Kitty/Sixel escape overlay for the image preview dialog, to be
   written after the cell frame; [None] on the blocks protocol or
   when no preview is open. *)
let graphics_overlay state =
  match state.panel with
  | Some (Image_preview, _) when not state.media_viewer ->
      Tui_pixel.image_preview_graphics ~width:(width state)
        ~height:(height state) ~failed:state.image_failed
        ~index:state.image_index state.screens.images
  | _ -> None

(* Cursor cell (0-based): prompt textarea position inside the
   content column. Hidden under a dialog or permission footer. *)

(* FormPrompt textarea cursor (form.tsx): textual fields and
   the custom-answer editor carry the hardware cursor at the
   end of the typed text; picking options shows none. The
   old cursor_of_state fell through to the prompt cursor,
   landing it under the form at the wrong row. *)
let form_cursor state =
  match visible_form state with
  | None -> None
  | Some view -> (
      if Form_present.confirm view then None
      else
        match Form_present.current_field view with
        | None -> None
        | Some field ->
            let layout = layout state in
            let strip = if layout.tabs_horizontal then 1 else 0 in
            let pad = if layout.content_width < 44 then 1 else 2 in
            let inner = max 1 (layout.content_width - (2 * pad)) in
            let form_len =
              List.length
                (form_lines ~color:false ~width:inner state view)
            in
            let form_top =
              strip + (height state - strip) - 1 - form_len
            in
            let body_top =
              1
              + (if view.view_title = "" then 0 else 2)
              + (if Form_present.single view then 0 else 2)
              + 2 (* heading + blank *)
            in
            let clamp_x x =
              max 0 (min x (width state - 1))
            in
            if Form_present.textual field then
              Some
                ( clamp_x
                    (layout.tabs_width + pad + 1 + 3
                    + Tui.text_width view.text),
                  form_top + body_top )
            else if view.editing && Form_present.has_custom field
            then
              let rows = Form_present.rows field in
              let spans =
                List.fold_left
                  (fun acc (_, _, description) ->
                    acc + 1
                    + match description with
                      | Some d when d <> "" -> 1
                      | _ -> 0)
                  0 rows
              in
              let multi = field.type_ = "multiselect" in
              let prefix =
                2
                + String.length
                    (Printf.sprintf "%d. " (List.length rows + 1))
                + if multi then 4 else 0
              in
              Some
                ( clamp_x
                    (layout.tabs_width + pad + 1 + prefix
                    + Tui.text_width view.text),
                  form_top + body_top + spans )
            else None)

(* config cursor.style/blinking -> DECSCUSR parameter *)
let cursor_style_param state =
  match (state.screens.cursor_style, state.screens.cursor_blinking) with
  | "underline", true -> Some 3
  | "underline", false -> Some 4
  | "line", true -> Some 5
  | "line", false -> Some 6
  | "default", _ -> Some 0
  | _, true -> Some 1
  | _, false -> Some 2

let cursor_of_state state =
  if match state.panel with Some ((Rename | Secret | Btw_prompt | Worktree_name | Open_new_worktree), _) -> true | _ -> false then
    Some
      (Tui_pixel.prompt_cursor ~width:(width state)
         ~height:(height state) ~value:state.rename_text
         ~cursor:state.rename_cursor)
  else if state.connect_view <> None then
    (* DialogPrompt textarea cursor, description rows above it *)
    let w = width state and h = height state in
    let bw = Tui_pixel.box_width ~width:w Tui_dialog.Medium in
    let inner = max 1 (bw - (2 * Tui_dialog.dialog_inset)) in
    let wrap text = Tui_dialog.wrap_line_count inner text in
    let cursor_at description_parts value cursor =
      let lay = Tui_pixel.prompt_layout ~width:w ~height:h () in
      let offset =
        match description_parts with
        | [] -> 0
        | parts ->
            List.fold_left ( + ) 0 parts + (List.length parts - 1) + 1
      in
      let x, _y =
        Tui_pixel.prompt_cursor ~width:w ~height:h ~value ~cursor
      in
      Some (x, lay.prompt_input_y + offset)
    in
    (match state.connect_view with
     | Some (Connect_key prompt) ->
         cursor_at
           (match prompt.cp_error with
            | Some error -> [ wrap error ]
            | None -> [])
           prompt.cp_text prompt.cp_cursor
     | Some (Connect_oauth_code (prompt, attempt))
     | Some (Connect_oauth_paste (prompt, attempt)) ->
         let paste =
           match state.connect_view with
           | Some (Connect_oauth_paste _) -> true
           | _ -> false
         in
         cursor_at
           ([ wrap attempt.instructions ]
           @ (match attempt.notice with
              | Some notice -> [ wrap notice ]
              | None -> [])
           @ [ List.length (Connect.link_rows ~terminal_width:w attempt.url) ]
           @ (if paste then [ wrap Connect.paste_waiting_text ] else [])
           @
           match prompt.cp_error with
           | Some error -> [ wrap error ]
           | None -> [])
           prompt.cp_text prompt.cp_cursor
     | Some (Connect_rename_account rename) ->
         cursor_at [] rename.text rename.cursor
     | Some (Connect_form form) -> (
         match connect_form_current form with
         | Some field
           when form.cf_editing
                || (field.field_type <> "boolean"
                   && field.field_type <> "multiselect"
                   && field.field_type <> "external"
                   && field.options = []) ->
             cursor_at
               ((match field.description with
                 | Some text -> [ wrap text ]
                 | None -> [])
               @
               match form.cf_error with
               | Some error -> [ wrap error ]
               | None -> [])
               form.cf_text form.cf_cursor
         | _ -> None)
     | _ -> None)
  else if dialog_open state then
    match state.dialog with
    | Some (_, dialog) ->
        (* search input cursor at the end of the filter *)
        let lay =
          Tui_dialog.layout ~width:(width state) ~height:(height state)
            dialog
        in
        let y =
          if dialog.search_in_title then lay.header_y
          else lay.header_y + lay.header_height - 1
        in
        Some
          ( lay.box_x + Tui_dialog.dialog_list_inset
            + Tui.text_width dialog.filter,
            y )
    | None -> None
  else if awaiting_visible_permission state then None
  else if visible_form state <> None then form_cursor state
  else
    (* Geometry shared with render_lines/content_lines_inner:
       tab strip row, body height, session column padding, home
       centering, footer/slot row counts. The old formula used
       the full height for the home block (ignoring the strip)
       and added the strip again for sessions, landing the
       cursor one row below the input text. *)
    let layout = layout state in
    let content = layout.content_width in
    let strip = if layout.tabs_horizontal then 1 else 0 in
    let body_height = max 1 (height state - strip) in
    let home = is_home state in
    let session_pad = if home then 0 else if content < 44 then 1 else 2 in
    let inner_width =
      if home then content else max 1 (content - (2 * session_pad))
    in
    let prompt_width = if home then min inner_width 75 else inner_width in
    let prompt_left = (inner_width - prompt_width + 1) / 2 in
    let padding = if prompt_width < 44 then 1 else 2 in
    let visual = prompt_visual ~prompt_width ~height:body_height state in
    let col = visual.pv_cursor_col in
    let shown = visual.pv_shown in
    let visible_index = visual.pv_cursor_row - visual.pv_start in
    let composer =
      List.length
        (Tui_sidebar.render_composer ~width:inner_width state.composer)
    in
    let footer_rows =
      List.length (slot_compose state "prompt.footer" [ "" ])
    in
    let app_shift =
      let slot = Tui_slot.slotted_for (slot_resolved state) "app" in
      if slot.Tui_slot.replace <> None then 0
      else
        List.length
          (Tui_slot.lines_of_claims
             (slot.Tui_slot.before @ slot.Tui_slot.prepend))
    in
    let row, excess =
      if home then
        let logo = if body_height < 12 then 0 else 4 in
        let update_rows =
          if
            state.update_dismissed
            || List.mem "opencode.home" state.plugin_disabled
          then 0
          else
            match
              Tui_screens.update_notification_of_state
                ~remote:state.screens.update_remote
                state.screens.update_state
            with
            | Some notification ->
                if Tui_feature.update_notification_text notification <> None
                then 1
                else 0
            | None -> 0
        in
        let slot_lines =
          max 0
            (List.length (slot_compose state "home.footer" [ "" ]) - 1)
        in
        (* block: logo + 2 gap + update + composer + prompt
           (pad + shown + pad + metadata + border) + footer *)
        let block =
          logo + 2 + update_rows + composer + shown + 4 + footer_rows
        in
        let avail = max 0 (body_height - 3 - slot_lines) in
        let slack = max 0 (avail - block) in
        let top = min slack (if slack <= 3 then slack else (slack - 2) / 2 + 3) in
        let total = top + block + (slack - top) + slot_lines + 3 in
        ( strip + top + logo + 2 + update_rows + composer + 1
          + visible_index,
          max 0 (total - body_height) )
      else
        let composer_top =
          List.length (slot_compose state "session.composer.top" [])
        in
        let bottom =
          composer_top + composer + shown + 4 + footer_rows + 1
        in
        (* rows below the cursor text row: remaining text rows,
           pad, metadata, bottom border, footer, trailing pad.
           Bottom-anchored: the tab strip is already inside
           [height], never added again. *)
        ( height state - 5 - footer_rows - (shown - 1 - visible_index),
          max 0 (bottom - body_height) )
    in
    let row = row + app_shift - excess in
    let x =
      layout.tabs_width + session_pad + prompt_left + 1 + padding + col
    in
    Some
      ( min x (max 0 (width state - 1)),
        max 0 (min row (height state - 1)) )
