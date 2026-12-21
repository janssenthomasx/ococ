type t = { id : string }
let current_opt () : t option = None
let ensure_started ~version:_ () = ()
let exposed_tool_name _registration = ""
let invoke_tool _provider ~name:_ ~input:_ ~session_id:_ ~agent:_ ~message_id:_ ~call_id:_ ~progress:_ ~generation:_ () = Error "stub"
let registrations_snapshot _provider = (0, [])
