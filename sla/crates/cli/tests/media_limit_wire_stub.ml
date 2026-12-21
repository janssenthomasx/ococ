let max_media_recoveries = 4
let route ~provider_id ~model_id ~base_url = if base_url="" then None else Some (provider_id ^ "/" ^ model_id ^ "@" ^ base_url)
let bound_history ~session_id:_ ~route:_ history = (history, (0,0))
let record_failure ~session_id:_ ~route:_ ~problem ~message:_ ~sent:_ = problem="media-limit" || problem="payload-too-large"
let clear_session _session = ()
