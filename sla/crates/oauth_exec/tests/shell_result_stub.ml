type info = { id : string; status : string; command : string; cwd : string; shell : string; file : string; exit : int option; signal : string option }
type capture = { output : string; truncated : bool; killed : string option }
type input = { info : info; capture : capture option }
type notification = { text : string; metadata : (string * Json.t) list }
let user_notification _input = { text=""; metadata=[] }
