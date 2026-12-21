type request = {
  session : Session.t; agent : string; model : Message.model_ref;
  prompt : string; files : Message.json list; delivery : Mini_service.delivery;
}
type state = { mini : Mini.state }
type engine = { mutable state : state }
type action = Exit | Clear_screen | Agent_cycle | Settings | Editor | New_session | Compact | None_action
type shell_result = { exit_code : int; output : string }
let set_structured_error _error = ()
let run_shell_command ~directory:_ ?register_kill:_ _command = { exit_code=0; output="" }
let live_entries _state = []
let footer_lines ~width:_ ~height:_ _state = []
let footer_cursor ~width:_ ~height:_ _state = None
let create ~options:_ session = { mini = { Mini.session; agent=""; entries=[]; input=""; cursor=0; notice=""; first=true } }
let create_engine ~on_frame:_ ~shell:_ ~on_settle:_ _transport state = { state }
let engine_snapshot engine = (0, engine.state)
let engine_state engine = engine.state
let engine_update engine f = engine.state <- f engine.state
let is_running _state = false
let engine_present_form _engine _request = None
let engine_submit _engine _text = None_action
let engine_drain_events _engine = []
let engine_tick _engine = ()
let engine_step_key _engine _key = None_action
let engine_close _engine = ()
