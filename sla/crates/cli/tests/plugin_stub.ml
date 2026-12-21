type entry = { target : string }
type operation = Add of { target : string } | Remove of { target : string }
type source = Local of string | Package of { target : string; version : string option; outdated : bool; updating : bool } | Sdk | Builtin
type features = { server : bool; tui : bool; runtime : bool }
type state = Active | Failed of { error : string; ref_ : string option }
type info = { id : string option; source : source; features : features; state : state }
let no_features = { server=false; tui=false; runtime=false }
let entries_of_config _config = ([], [])
let entry_target entry = entry.target
let builtin_enabled_of_config _config _id = true
let operation_of_entry entry = Ok (Add { target=entry.target })
let apply_operations operations = operations
let is_skipped_target _target = false
let package_id path = path
let package_name _directory = None
type entrypoints = { server : string option; tui : string option }
let resolve_entrypoints ?name:_ _path = { server=None; tui=None }
let features_of_entrypoints (entrypoints : entrypoints) = { server=entrypoints.server <> None; tui=entrypoints.tui <> None; runtime=false }
let resolve_target ~config_directory:_ target = target
let discover_in _directory = []
let failed_state error = Failed { error; ref_=None }
let format_list _infos _extra = ""
type tui_row = { target : string; version : string option }
let list_output ~builtin:_ _plugins _rows = ""
let display_version version = version
let add_target_error = ""
let added_message ~package:_ ~config_path:_ ~changed:_ = ""
let tui_added_message ~package:_ ~config_path:_ = ""
let removed_message ~package:_ ~paths:_ = ""
let check_output _infos = ""
let no_updates_available = ""
type configuration_target = Server_config | Tui_config
let configuration_target _entrypoints : configuration_target option = None
let invalid_global_configuration _message = ""
let invalid_plugins_configuration _message = ""
type runtime = Server | Tui
type inventory_item = { runtime : runtime; target : string; name : string; version : string option; outdated : bool; error : string option }
let updated_message (_item : inventory_item) = ""
let update_failed_message (_item : inventory_item) _error = ""
let check_failed_message (_item : inventory_item) _error = ""
let normalize_path path = path
let not_configured _target = ""
let builtin_infos_of_operations _operations = ([], [])
let tui_enabled_of_targets _targets _id = true
let runtime _info = false
let tui _info = false
