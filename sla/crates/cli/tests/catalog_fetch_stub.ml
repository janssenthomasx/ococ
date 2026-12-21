let base64_encode data = data
let base64_decode data = Some data
type options = { source : string; file : string option; fetch_enabled : bool; cache_dir : string }
type t = { options : options }
let default_options ~app_version:_ ~user_agent:_ ~cache_dir = { source=""; file=None; fetch_enabled=true; cache_dir }
let create options = { options }
let get _t = Ok []
type refresh_outcome = Refreshed_catalog of Models_catalog.catalog | Unchanged
let refresh _t = Unchanged
let release_transient _t = ()
let source _t = ""
