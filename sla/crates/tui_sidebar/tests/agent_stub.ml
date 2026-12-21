type mode = Subagent | Primary | All
type instructions = Text of string | Selected_unselected of { selected : string; unselected : string }
type request = { settings : Json.t; headers : (string * string) list; body : Json.t }
let empty_request = { settings = Json.Object []; headers = []; body = Json.Object [] }
type info = { id : string; name : string; model : Model_ref.t option; request : request; system : string option; instructions : instructions option; description : string option; mode : mode; hidden : bool; color : string option; steps : int option; permissions : string list }
let default_info id = { id; name = id; model = None; request = empty_request; system = None; instructions = None; description = None; mode = Primary; hidden = false; color = None; steps = None; permissions = [] }
