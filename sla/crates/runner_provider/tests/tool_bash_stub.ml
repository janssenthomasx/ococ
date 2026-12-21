let codemode_timeout_ms = 600000
let codemode_max_timeout_ms = 7200000
let persistent_marker = "persistent shell marker"
let background_parameter ?(wait=false) () = "background wait=" ^ string_of_bool wait
let select_shell () = "/bin/bash"
let description ~shell ~persistent () = "Shell " ^ shell ^ " persistent=" ^ string_of_bool persistent
