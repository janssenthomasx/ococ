module Google_quota = struct
  let user_agent version = "opencode/" ^ version
  let rewrite_url url = url
  let rewrite_error ~status ~body ~retry_after_header =
    if status=429 then Some (429, "google quota retry", retry_after_header)
    else if status=402 then Some (402, "google quota exceeded", None)
    else (ignore body; None)
end
module Copilot_auto = struct
  let session_token_header session_id model_id = if model_id="auto" then Some ("x-copilot-session", session_id) else None
  type route = { model : string; reroute : bool }
  let tier_error ~tier:_ ~known_tiers:_ = None
  let get _session_id : route option = None
  let usable ~now_ms:_ ~account:_ ~tier:_ route = Some route
  let request_body ~prompt:_ ~has_image:_ ~tier:_ = Json.Object []
  let decode_picked _json = None
  let decide ~now_ms:_ ~account:_ ~tier:_ ~previous:_ ~picked:_ ~available:_ ~remotes:_ : (route, string) result = Error ""
  let put ~now_ms:_ _session_id _route = ()
  let mark_reroute _session_id = ()
end
module Copilot = struct
  type remote = { id : string }
  let api_version = "2026-08-01"
  let user_api_version = "2026-08-01"
  let decode_models _json = []
  let decode_tiers _json = []
  let derive ~root:_ _remotes models _tiers = models
  let route_catalog ~root:_ model = model
  let standard_tiers = []
end
module Gitlab_discovery = struct let discover _a = [] let decode _json = [] let headers _token = [] let instance_url ~credential_instance:_ ~provider_instance:_ ~env_instance:_ = "" let query = "" end
module Litellm = struct let discover _a = [] let apply ~configured:_ models _discovered = models let decode_info _json = [] let decode_listed _json = [] end
let digitalocean_models _a = []
let gitlab_apply models _discovered = models
let google_plan_snapshot snapshot = snapshot
let merge_settings _base overlay = Json.Object overlay
