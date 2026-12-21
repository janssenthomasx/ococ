let release_identity () = ("latest", "2.5.1")
let attach_serve_db ~deep:_ ~db:_ ~directory:_ ~project_id:_ = ()
let entries_configs _entries = []
let formatter_of_config ~directory:_ _config = Formatter.make ()
let identity_service ~env:_ ~entries:_ ~credentials:_ ~save:_ : Identity.service = { get=(fun _ -> None); token=(fun id -> Error (Identity.Not_found id)); headers=(fun h -> Ok h) }
let load_plugins ~install:_ ~config_directories:_ ~config_directory:_ ~entries:_ ~agents ~catalog ~commands:_ = (agents, catalog, [], None, None)
let goal_create ~deep:_ ~wake:_ ~on_enqueued:_ ~on_title_changed:_ ~store:_ ~db:_ ~generate:_ ~emit_changed:_ ~persist:_ ~compact:_ () = { Goal_wire.id = "" }
let goal_ops _a = []
let compact_admission ~deep:_ ~store:_ ~session_id:_ = Ok ()
let disarm_all_timers () = ()
let auth_integrations _entries = []
let machine_relays_of_entries _entries = []
let pty_handoff_of_string _s = None
let pty_handoff_warning = ""
let handler_error_pretty _e _backtrace = ""
let start_v _a = ()
let v = ()
let worktree_project ~db:_ ~id ~worktree = { Worktree.id; worktree; start_command=None }

let auth_integrations ~entries:_ ~credentials:_ rows = rows
let v1_status_json ~db_path:_ = Json.Object []
let start_v1_migration ~db_path:_ ~data_dir:_ = ()
