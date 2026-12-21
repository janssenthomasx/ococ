module Copilot = struct
  let api_version = "2026-08-01"
  let normalize_domain input =
    let s = if String.length input>=8 && String.sub input 0 8="https://" then String.sub input 8 (String.length input-8) else if String.length input>=7 && String.sub input 0 7="http://" then String.sub input 7 (String.length input-7) else input in
    if String.length s>0 && s.[String.length s-1]='/' then String.sub s 0 (String.length s-1) else s
  let base_url_of_metadata ~api_endpoint ~enterprise_url = match api_endpoint with Some e when e<>"" -> e | _ -> (match enterprise_url with Some d when d<>"" -> "https://api." ^ normalize_domain d | _ -> "https://api.github.com")
  let interaction_type ~kind ~is_child = if is_child then "conversation-child" else if kind="primary" then "conversation-agent" else kind
end
module Gateway_plugin = struct
  type spec = { provider_id : string; key_env : string list; base_url_env : string list; key_header : string option; default_root : string option; non_chat_markers : string list; max_pages : int option }
  let kong = { provider_id="kong"; key_env=["KONG_API_KEY"]; base_url_env=["KONG_BASE_URL"]; key_header=Some "apikey"; default_root=None; non_chat_markers=[]; max_pages=None }
  let bifrost = { provider_id="bifrost"; key_env=["BIFROST_API_KEY"]; base_url_env=["BIFROST_BASE_URL"]; key_header=Some "x-bf-vk"; default_root=None; non_chat_markers=[]; max_pages=None }
  let portkey = { provider_id="portkey"; key_env=["PORTKEY_API_KEY"]; base_url_env=["PORTKEY_BASE_URL"]; key_header=Some "x-portkey-api-key"; default_root=Some "https://api.portkey.ai"; non_chat_markers=[]; max_pages=None }
  let litellm = { provider_id="litellm"; key_env=["LITELLM_API_KEY"]; base_url_env=["LITELLM_BASE_URL"]; key_header=None; default_root=None; non_chat_markers=[]; max_pages=None }
end
