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
end
