let stream ~on_event:_ _config _request = Error (Session_runner.provider_error { Message.type_=""; message=""; status=None; retryAfterMs=None })
let credential_id_of _config _request = None
let compact_native _config _request ~retained:_ = Error (Session_runner.provider_error { Message.type_=""; message=""; status=None; retryAfterMs=None })
