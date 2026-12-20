type open_session = {
  session_id : string;
  title : string;
  directory : string;
  project_name : string option;
  project_canonical : string option;
  updated_ms : float;
  attention : bool;
  running : bool;
  in_tab : bool;
  parent_id : string option;
  archived : bool;
}
type open_project = {
  project_id : string option;
  canonical : string;
  name : string option;
  vcs_git : bool;
}
type stash_entry = { stash_id : string; text : string; timestamp_ms : float }
type shell_view = {
  shell_command : string;
  shell_status : string;
  shell_output : string option;
  shell_omitted : bool;
  shell_error : string option;
}
type pair_info = { urls : string list; code : string; expires_in : int }
let pair_info_of ~urls ~code ~expires_in = { urls; code; expires_in }
type pair_load = Pair_loading | Pair_loaded of pair_info | Pair_failed of string
type update_state =
  | Update_checking
  | Update_current
  | Update_available_version of string
  | Update_check_failed of string
type data = {
  home : string;
  open_sessions : open_session list;
  open_projects : open_project list;
  open_worktrees : (string * string list) list;
  workspace_current_directory : string option;
  workspace_project_id : string;
  highlights_version : string;
  pair_load : pair_load;
  update_state : update_state;
  experiments_config : (string * bool) list;
  session_scrollbar : bool;
  mouse_enabled : bool;
  session_thinking_show : bool;
  session_grouping_auto : bool;
  session_verbosity : string;
  session_markdown_source : bool;
  session_tps : bool;
  experiments_flag_enabled : string -> bool;
  experiments_flag_source_env : string -> bool;
  stash_entries : stash_entry list;
  diff_lines : string list;
  plugin_lines : string list;
  stats_lines : string list;
  terminal_lines : string list;
  diff_files : Tui_feature.diff_file list;
  diff_source : string;
  diff_source_detail : string option;
  diff_loading : bool;
  plugin_entries : Tui_feature.plugin_entry list;
  stats_input : Tui_feature.stats_input option;
  keybinds : (string * string list) list;
  leader_timeout_ms : int;
  cursor_style : string;
  cursor_blinking : bool;
  diff_branches : string list;
  diff_branch_search : string -> (string list, string) result;
}
let default_data =
  {
    home = "";
    open_sessions = [];
    open_projects = [];
    open_worktrees = [];
    workspace_current_directory = None;
    workspace_project_id = "";
    highlights_version = "";
    pair_load = Pair_loading;
    update_state = Update_checking;
    experiments_config = [];
    session_scrollbar = false;
    mouse_enabled = true;
    session_thinking_show = false;
    session_grouping_auto = true;
    session_verbosity = "low";
    session_markdown_source = false;
    session_tps = true;
    experiments_flag_enabled = (fun _ -> false);
    experiments_flag_source_env = (fun _ -> false);
    stash_entries = [];
    diff_lines = [];
    plugin_lines = [];
    stats_lines = [];
    terminal_lines = [];
    diff_files = [];
    diff_source = "branch";
    diff_source_detail = None;
    diff_loading = false;
    plugin_entries = [];
    stats_input = None;
    keybinds = [];
    leader_timeout_ms = 2000;
    cursor_style = "block";
    cursor_blinking = true;
    diff_branches = [];
    diff_branch_search = (fun _ -> Ok []);
  }
