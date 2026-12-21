type field = { key : string; title : string option; description : string option; type_ : string; required : bool; custom : bool; default : string option; options : (string * string * string option) list }
type outcome = Answered of (string * Json.t) list | Cancelled
let present ~session_id:_ ~title:_ ~fields:_ ~timeout_ms:_ = None
let presenter : (string -> outcome option) option ref = ref None
