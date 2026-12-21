let plugin_id = "goal"
type status = Active | Paused | Complete
type state = { objective : string; status : status; kind : string; max_rounds : int; reason : string option }
let state_to_json _state = Json.Object []
let max_rounds = 25
type background_kind = Shell | Image | Video | Subagent | Codemode
type background = { kind : background_kind; session_id : string; command : string }
