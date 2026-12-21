type plugin_entry = { kind : [ `Available | `Installed ]; version : string; remote : bool }
type stats_input = { session_ids : string list }
let diff_file _path = ""
type diff_file = { path : string }
