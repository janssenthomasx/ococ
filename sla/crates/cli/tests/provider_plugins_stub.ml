module Copilot = struct
  let api_version = "2026-08-01"
  let normalize_domain input =
    let s = if String.length input>=8 && String.sub input 0 8="https://" then String.sub input 8 (String.length input-8) else if String.length input>=7 && String.sub input 0 7="http://" then String.sub input 7 (String.length input-7) else input in
    if String.length s>0 && s.[String.length s-1]='/' then String.sub s 0 (String.length s-1) else s
  let base_url_of_metadata ~api_endpoint ~enterprise_url = match api_endpoint with Some e when e<>"" -> e | _ -> (match enterprise_url with Some d when d<>"" -> "https://api." ^ normalize_domain d | _ -> "https://api.github.com")
  let client_id = "copilot-client"
  let token_url domain = "https://" ^ domain ^ "/login/oauth/access_token"
  let user_url domain = "https://" ^ (match domain with Some d -> d | None -> "api.github.com") ^ "/user"
  let user_api_version = "2026-08-01"
  let entitlement_error ~chat_enabled:_ ~can_signup_for_limited:_ = None
  let device_url domain = "https://" ^ domain ^ "/login/device/code"
  let interaction_type ~kind ~is_child = if is_child then "conversation-child" else if kind="primary" then "conversation-agent" else kind
end
module Gateway_plugin = struct
  type spec = { provider_id : string; key_env : string list; base_url_env : string list; key_header : string option; default_root : string option; non_chat_markers : string list; max_pages : int option }
  let kong = { provider_id="kong"; key_env=["KONG_API_KEY"]; base_url_env=["KONG_BASE_URL"]; key_header=Some "apikey"; default_root=None; non_chat_markers=[]; max_pages=None }
  let bifrost = { provider_id="bifrost"; key_env=["BIFROST_API_KEY"]; base_url_env=["BIFROST_BASE_URL"]; key_header=Some "x-bf-vk"; default_root=None; non_chat_markers=[]; max_pages=None }
  let portkey = { provider_id="portkey"; key_env=["PORTKEY_API_KEY"]; base_url_env=["PORTKEY_BASE_URL"]; key_header=Some "x-portkey-api-key"; default_root=Some "https://api.portkey.ai"; non_chat_markers=[]; max_pages=None }
  let litellm = { provider_id="litellm"; key_env=["LITELLM_API_KEY"]; base_url_env=["LITELLM_BASE_URL"]; key_header=None; default_root=None; non_chat_markers=[]; max_pages=None }
end

module Chatgpt = struct
  let resource = "https://api.openai.com/v1"
  let token_sharing_scope = "token-sharing"
  let issuer = "https://auth.openai.com"
  let token_url = "https://auth.openai.com/oauth/token"
  let revoke_url = "https://auth.openai.com/oauth/revoke"
  let expired_storage_key = "expired"
  let agent_name = "opencode"
  let host_id_storage_key = "host"
  let registration_client_id = "chatgpt-client"
end
module Xai = struct
  let issuer = "https://auth.x.ai"
  let client_id = "xai-client"
  let device_grant = "urn:ietf:params:oauth:grant-type:device_code"
  let scope = "openid"
end
module Gitlab = struct
  let legacy_client_id = "gitlab-client"
  let redirect_uri = "http://localhost/callback"
  let bundled_client_id = "gitlab-bundled"
  let gitlab_com_host = "gitlab.com"
  let oauth_scope = "api"
end
module Poe = struct
  let refresh_error = "poe refresh failed"
  let authorize_url ~redirect_uri:_ ~state:_ ~challenge:_ = "https://poe.com/authorize"
  let callback_error ~state:_ ~param:_ = None
  let cancelled ~state:_ ~param:_ = false
  let client_id = "poe-client"
  let expires ~now_ms:_ _expires_in = Ok 0
  let token_url = "https://poe.com/token"
end
let gateway_url url path = Some (url ^ path)

module Snowflake = struct
  let client_id = "snowflake-client"
  let issuer account = "https://" ^ account ^ ".snowflakecomputing.com"
end
type auth_kind = Env | Oauth | Api_key
type auth_method = { kind : auth_kind; env_names : string list }
type plugin = { integration_id : string; methods : auth_method list }
let all : plugin list = []
let ends_with ~suffix text = String.length text >= String.length suffix && String.sub text (String.length text - String.length suffix) (String.length suffix) = suffix
let strip_trailing_slashes text = text
let local_model _plugin _id = None
type local_model = { id : string; name : string; family : string option; decision : bool; tools : bool; vision : bool; context : int option }
module Local = struct let package = "local" let decision_package = "local-decision" let root_of ~suffixes:_ url = url end
module Ollama = struct let origin = "http://localhost:11434" let strip_suffixes = [] let decode ~tags:_ ~show:_ = [] end
module Lmstudio = struct let origin = "http://localhost:1234" let strip_suffixes = [] let decode _json = [] end
module Vllm = struct let origin = "http://localhost:8000" let decode _json = [] end
module Attribution = struct type rule = { id : string; configured_only : bool } let rules = [] let apply ?configured:_ _rule providers = providers end
