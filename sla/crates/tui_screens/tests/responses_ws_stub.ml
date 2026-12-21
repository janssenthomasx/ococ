type outcome = Done | Fallback | Failed of Provider_transport.error
let execute ~session:_ ~name:_ ~idle_timeout_ms:_ ?rotate_after_ms:_ _request ~on_payload:_ = Fallback
