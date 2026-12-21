let provider_id = "opencode"
let default = []
let default_model ~getenv:_ ~connected:_ ~connected_ids:_ ~configured:_ ~recent:_ _catalog = None
let disable_free ~getenv:_ = false
let prepare ~getenv:_ ~connected:_ catalog = catalog
let available_catalog ~getenv:_ ~connected:_ ~connected_ids:_ catalog = catalog
