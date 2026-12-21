type plugin_entry = { id : string option; kind : [ `Available | `Installed ]; version : string; remote : bool; runtime : [ `Tui | `Server ]; status : string }
type stats_input = { session_ids : string list }
type diff_file = { path : string }
let diff_file path = { path }
let builtin_tui_plugins = []
let builtin_plugin_entries ~active:_ : plugin_entry list = []
let plugin_entries_of_infos _infos : plugin_entry list = []
type tui_plugin_registration = { id : string; plugin_active : bool }
let tui_plugin_register id = { id; plugin_active=false }
let tui_plugin_deactivate reg ~cleanup = (reg, cleanup ())
let tui_plugin_activate reg ~setup = (reg, Result.map (fun _ -> ()) (setup ()))
type update_notification = { kind : [ `Available | `Installed ]; version : string; remote : bool }
