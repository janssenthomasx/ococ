type kind = Directory | File
type context = { directory : string; project_directory : string; home : string; environment_id : string; type_following : string -> kind option; exists : string -> bool; ready : bool }
type external_directory_request = { resource : string; save : string option }
type resolved = { external_directory : external_directory_request option; resource : string }
let resolve_path ~home:_ cwd path = if String.length path > 0 && path.[0] = '/' then path else cwd ^ "/" ^ path
let resolve _context ?kind:_ path = { external_directory = None; resource = path }
let contains _root _path = false
let always _target = "*"
let external_directory_request _targets = None
