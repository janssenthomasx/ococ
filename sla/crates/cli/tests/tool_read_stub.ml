let resolve ~cwd path = if String.length path > 0 && path.[0] = '/' then path else cwd ^ "/" ^ path
type discover_info = { absolute : string; is_directory : bool; external_ : bool }
let contains ~root:_ _path = false
