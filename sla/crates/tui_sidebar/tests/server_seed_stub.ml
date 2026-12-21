type flag_state = { enabled : bool }
let resolve_flags ~getenv:_ ~channel:_ _entries = [("media_blob", { enabled=false })]
