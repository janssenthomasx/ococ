let codemode_timeout_ms = 600000
let codemode_max_timeout_ms = 7200000
let persistent_marker = "persistent shell marker"
let background_parameter ?(wait=false) () = "background wait=" ^ string_of_bool wait
let select_shell () = "/bin/bash"
let description ~shell ~persistent () = "Shell " ^ shell ^ " persistent=" ^ string_of_bool persistent
let codemode_description ~shell ~timeout:_ ~persistent:_ () = "Shell " ^ shell
let truncate_output ?max_lines:_ ?max_bytes:_ ~full_output_path:_ raw = (raw, false)
let timed_out_message ~command:_ ~timeout ~output:_ ~full_output_path:_ ~capped:_ = "timed out after " ^ string_of_int timeout
type input = { command : string; workdir : string option; timeout : int option; background : bool option }
let persistent_automation_error = "persistent automation not allowed"
let permission_requests ~cwd:_ _input = []
let resolve ~cwd path = if String.length path > 0 && path.[0] = '/' then path else cwd ^ "/" ^ path
let shell_environment ?session_id:_ ~extra_env:_ () = []
let truncate_file ~full_output_path:_ _path = ("", false)
let utf8_lossy s = s
type permission_request = { action : string; resources : string list; metadata : (string * Message.json) list; save : string list option }
