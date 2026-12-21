type host = { id : string }
type rpc_failure = { type_ : string; message : string; data : Json.t option }
let rpc_call ?timeout_ms:_ _host ~rpc_id:_ ~method_name:_ ~input:_ = Error { type_="rpc.unavailable"; message=""; data=None }
