let timing_log _name _started = ()
type reference = { ref_name : string; ref_path : string; ref_description : string option; ref_hidden : bool }
type data = { id : string }
type hooks = {
  on_pending_admit : Tui_app.pending_prompt -> unit;
  on_pending_update : string -> string -> [ `Cancel | `Steer | `Queue ] -> unit;
  on_shell : string -> (unit, string) result;
  on_turn_settled : Session.t -> unit;
  on_session_changed : Session.t -> unit;
  on_refresh_data : unit -> data option;
  on_startup_data : unit -> data option;
  on_rename_submit : string -> string -> (unit, string) result;
  on_session_delete : string -> (unit, string) result;
  on_connect_selected : Tui_app.state -> string -> Tui_app.state;
  on_connect_prompt_warning : Tui_app.state -> Tui_app.state;
  on_mcp_sign_in : Tui_app.state -> string -> Tui_app.state;
  on_connect_action : Tui_app.state -> Connect_exec.action -> Tui_app.state;
  on_connect_poll : Tui_app.state -> Tui_app.state * bool;
  on_secret_submit : string -> string -> (unit, string) result;
  on_secret_remove : string -> (unit, string) result;
  on_plugin_action : string -> (Tui_feature.plugin_entry list option, string) result;
  on_plugin_pending_dialogs : (Tui_plugin_js.dialog_request -> Json.t) -> bool;
  on_plugin_panel_close : unit -> unit;
  on_plugin_slots : Tui_plugin_js.slot_input -> (string * string * string) list * Tui_plugin_js.panel_event list;
  on_plugin_command : (Tui_plugin_js.dialog_request -> Json.t) -> string -> string option -> string list;
  on_service_restart : unit -> (unit, string) result;
  on_location_reload : unit -> (unit, string) result;
  on_workspace_delete : string -> unit;
  on_workspace_refresh : unit -> unit;
  on_open_new_worktree : string -> string option -> (Session.t, string) result;
  on_workspace_move : Tui_app.state -> [ `Move | `Open ] -> Worktree.selection -> (Session.t, string) result;
  on_command : string -> bool;
}
let usage_of_session _session = (0, 0., None)
let data_of ~light:_ ~directory:_ ~goal_enabled:_ ~mcp_servers:_ ~skills:_ ~references:_ ?default_model:_ ?goal:_ ~plugin_commands:_ ~server_commands:_ ~plugin_slot_texts:_ ?plugin_panel:_ ?workspace_name:_ ~catalog:_ ~agents:_ ~store:_ ~screens:_ ~usage_view:_ ~settings_stored:_ ~integrations:_ () = { id="" }
let hooks_of_env _env : hooks = Obj.magic ()
let run ?model:_ ?provider:_ ?variant:_ ~auto:_ ~directory:_ ~data:_ ~hooks:_ ~transport:_ _session = 0
let load_pinned () = []
let save_pinned _pinned = ()
