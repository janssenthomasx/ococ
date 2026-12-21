let notify_deleted _id = ()
let execute_server_command ~session_id:_ ~name:_ ~text:_ ~payload:_ = None
type t = { id : string }
type execute_input = { text : string; files : Json.t list; agents : Json.t list; skills : Json.t list; delivery : Mini_service.delivery }
let clear_current _t = ()
let context _t ~session_id:_ history = history
let execute _t ~session_id:_ _input = Ok false
let idle _t ~session_id:_ ~background:_ = ()
let on_event _t ~session_id:_ _event = ()
let rpc_get _t _session_id = None
let set_current _t _id = ()

let execute_outcome _t ~session_id:_ _input = Ok false
