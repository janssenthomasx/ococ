type selection = New of { name:string option }
               | Directory of { directory:string; subdirectory:bool }
let selection_s = function
  | New { name } -> "new:" ^ Twlog.opt_s name
  | Directory { directory; subdirectory } ->
      "dir:" ^ Twlog.esc directory ^ ":" ^ Twlog.bool_s subdirectory
