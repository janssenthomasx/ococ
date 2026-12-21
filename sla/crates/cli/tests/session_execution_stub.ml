let await_idle _session_id = ()
let is_active _session_id = false
let active () = []
let interrupt _session_id = false
let settle_asks _session_id = ()

type claim = Owned | Busy | Reentrant
let claim_drain _session_id = Owned
let is_interrupted _session_id = false
let finish_drain _session_id = ()

let begin_drain _session_id = true
let is_owner _session_id = false
let is_active _session_id = false
let interrupt _session_id = false
