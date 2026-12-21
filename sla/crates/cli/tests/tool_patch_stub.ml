type chunk = { old_lines : string list; new_lines : string list }
type hunk = Add of { path : string; contents : string } | Delete of { path : string } | Update of { path : string; move_path : string option; chunks : chunk list }
let parse _text = Error "stub"
let derive _path _chunks old_text = Ok (old_text, ())
