(* Core provider plugins, mirroring
   packages/core/src/plugin/provider/*.ts (read as plain text only).
   Each plugin registers integration auth methods (env/key/oauth/
   external), derives provider settings/headers, and some discover
   models from a remote/local endpoint. This module ports the pure
   decisions: descriptors, URL/settings derivation, header sets,
   discovery response decoding/filtering, and error wording. The
   Effect wiring (refresh loops, credential store, HTTP) stays with
   the caller, as in the other provider sections. *)

type method_kind = Env | Key | Oauth | External

type form_field = {
  key : string;
  title : string;
  placeholder : string option;
  required : bool;
}

type auth_method = {
  kind : method_kind;
  method_id : string option;
  label : string option;
  env_names : string list;
  form : form_field list;
}

type plugin = {
  plugin_id : string;
  provider_id : string;
  integration_id : string;
  methods : auth_method list;
  (* Model discovery endpoint path relative to the provider base, if
     the plugin discovers models itself. *)
  discovery_path : string option;
  default_base_url : string option;
  key_header : string option;
}

let env_method names =
  { kind = Env; method_id = None; label = None; env_names = names; form = [] }

let key_method ?form label =
  {
    kind = Key;
    method_id = None;
    label = Some label;
    env_names = [];
    form = Option.value form ~default:[];
  }

let oauth_method ?(method_id = "browser") label =
  {
    kind = Oauth;
    method_id = Some method_id;
    label = Some label;
    env_names = [];
    form = [];
  }

let external_method method_id label =
  {
    kind = External;
    method_id = Some method_id;
    label = Some label;
    env_names = [];
    form = [];
  }

let field key title placeholder =
  { key; title; placeholder = Some placeholder; required = true }

let plugin plugin_id provider_id methods =
  {
    plugin_id;
    provider_id;
    integration_id = provider_id;
    methods;
    discovery_path = None;
    default_base_url = None;
    key_header = None;
  }

(* ---------- shared helpers (gateway.ts, configured.ts) ---------- *)

let trim = String.trim

let strip_trailing_slashes s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = '/' do
    decr n
  done;
  String.sub s 0 !n

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let contains_ci needle haystack =
  let n = String.lowercase_ascii needle in
  let h = String.lowercase_ascii haystack in
  let ln = String.length n and lh = String.length h in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

(* gateway.ts gatewayURL: http(s) only, query/hash dropped, trailing
   slashes dropped, and the client suffix removed. *)
let gateway_url input suffix =
  let input = trim input in
  if not (starts_with ~prefix:"http://" input || starts_with ~prefix:"https://" input)
  then None
  else
    let cut =
      let rec find i =
        if i >= String.length input then String.length input
        else if input.[i] = '?' || input.[i] = '#' then i
        else find (i + 1)
      in
      find 0
    in
    let path = strip_trailing_slashes (String.sub input 0 cut) in
    (* A bare origin with no host is not a URL. *)
    let scheme_end = if starts_with ~prefix:"https://" path then 8 else 7 in
    if String.length path <= scheme_end then None
    else if suffix <> "" && ends_with ~suffix path then
      Some (String.sub path 0 (String.length path - String.length suffix))
    else Some path

(* gateway.ts catalogAliases / makers, for resolving a gateway model
   ID's catalog entry. *)
let catalog_aliases =
  [
    ("bedrock", "amazon-bedrock");
    ("fireworks", "fireworks-ai");
    ("gemini", "google");
    ("opencode-zen", "opencode");
    ("vertex", "google-vertex");
  ]

let catalog_makers = [ "openai"; "anthropic"; "google"; "xai"; "mistral"; "deepseek" ]

(* Catalogs to search, in order, for a gateway model id; [self] (the
   gateway's own provider) is never searched, and a Portkey-style
   [@slug/] prefix names no catalog. Returns (catalogs, candidates). *)
let catalog_search ~self id =
  let slash = try String.index id '/' with Not_found -> -1 in
  let prefix =
    if slash > 0 && not (starts_with ~prefix:"@" id) then
      Some (String.sub id 0 slash)
    else None
  in
  let bare =
    if slash > 0 then String.sub id (slash + 1) (String.length id - slash - 1)
    else id
  in
  let own =
    Option.map
      (fun p -> Option.value (List.assoc_opt p catalog_aliases) ~default:p)
      prefix
  in
  let catalogs =
    (match own with Some o -> [ o ] | None -> [])
    @ List.filter (fun m -> Some m <> own) catalog_makers
    |> List.filter (fun c -> c <> self)
  in
  (catalogs, [ id; bare ])

let user_agent ~channel ~version ~name =
  Printf.sprintf "opencode/%s/%s/%s" channel version name

(* ---------- github-copilot.ts ---------- *)

module Copilot = struct
  let client_id = "Ov23li8tweQw6odWQebz"
  let api_version = "2026-08-01"
  let user_api_version = "2025-04-01"
  let polling_safety_margin_ms = 3000
  let utility_title_models = [ "gpt-4o-mini" ]

  let normalize_domain input =
    (* github-copilot.ts normalizeDomain: no trim, strip scheme,
       remove exactly one trailing slash. *)
    let s =
      if starts_with ~prefix:"https://" input then
        String.sub input 8 (String.length input - 8)
      else if starts_with ~prefix:"http://" input then
        String.sub input 7 (String.length input - 7)
      else input
    in
    if ends_with ~suffix:"/" s then String.sub s 0 (String.length s - 1)
    else s

  let device_url domain = "https://" ^ domain ^ "/login/device/code"
  let token_url domain = "https://" ^ domain ^ "/login/oauth/access_token"

  let user_url enterprise =
    (match enterprise with
     | Some domain -> "https://api." ^ normalize_domain domain
     | None -> "https://api.github.com")
    ^ "/copilot_internal/user"

  let base_url enterprise =
    match enterprise with
    | Some domain -> "https://copilot-api." ^ normalize_domain domain
    | None -> "https://api.githubcopilot.com"

  (* Account-specific endpoint from credential metadata wins. *)
  let base_url_of_metadata ~api_endpoint ~enterprise_url =
    match api_endpoint with
    | Some endpoint when trim endpoint <> "" ->
        strip_trailing_slashes (trim endpoint)
    | _ -> base_url enterprise_url

  (* Only an explicit entitlement denial blocks login. *)
  let entitlement_error ~chat_enabled ~can_signup_for_limited =
    if chat_enabled then None
    else if can_signup_for_limited then
      Some
        "This GitHub account is not signed up for GitHub Copilot. Sign up \
         for Copilot Free at https://github.com/features/copilot/plans and \
         connect again."
    else
      Some
        "This GitHub account does not have GitHub Copilot access. It needs \
         an active Copilot subscription or a seat assigned by an \
         organization."

  let interaction_type ~kind ~is_child =
    match kind with
    | "compaction" -> "conversation-compaction"
    | "title" -> "conversation-background"
    | _ when is_child -> "conversation-subagent"
    | _ -> "conversation-agent"

  (* applyHeaders: the chat request header set. *)
  let request_headers ~token ~user_agent ~agent ~vision ~existing_initiator =
    let headers =
      [
        ("Authorization", "Bearer " ^ token);
        ("User-Agent", user_agent);
        ("Openai-Intent", "conversation-edits");
        ("X-GitHub-Api-Version", api_version);
      ]
    in
    let headers =
      if agent then headers @ [ ("x-initiator", "agent") ]
      else if existing_initiator then headers
      else headers @ [ ("x-initiator", "user") ]
    in
    if vision then headers @ [ ("Copilot-Vision-Request", "true") ] else headers
end

(* ---------- azure.ts ---------- *)

module Azure = struct
  let cognitive_scope = "https://cognitiveservices.azure.com/.default"
  let foundry_scope = "https://ai.azure.com/.default"
  let management_scope = "https://management.azure.com/.default"
  let management_url = "https://management.azure.com"

  let resource_url name = "https://" ^ name ^ ".openai.azure.com/openai"

  (* /^[a-zA-Z0-9][a-zA-Z0-9-]*$/ *)
  let valid_resource_name name =
    let alnum c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
    in
    String.length name > 0
    && alnum name.[0]
    && String.for_all (fun c -> alnum c || c = '-') name

  let token_command scope =
    [ "account"; "get-access-token"; "--scope"; scope; "--output"; "json" ]
end

(* ---------- cloudflare-*.ts ---------- *)

module Cloudflare = struct
  let account_field =
    field "accountId" "Enter your Cloudflare Account ID"
      "e.g. 1234567890abcdef1234567890abcdef"

  let gateway_field =
    field "gatewayId" "Enter your Cloudflare AI Gateway ID" "e.g. my-gateway"

  let workers_endpoint account_id =
    "https://api.cloudflare.com/client/v4/accounts/" ^ account_id ^ "/ai/v1"

  (* Workers AI: form only when neither a configured baseURL nor an
     account id (settings or env) is known. *)
  let workers_form ~configured_base_url ~account_id =
    if configured_base_url <> None || account_id <> None then []
    else [ account_field ]

  (* AI Gateway: fields for whichever of account/gateway is unknown,
     none when a baseURL is configured. *)
  let gateway_form ~configured_base_url ~account_id ~gateway_id =
    if configured_base_url <> None then []
    else
      (if account_id = None then [ account_field ] else [])
      @ if gateway_id = None then [ gateway_field ] else []
end

(* ---------- openrouter.ts ---------- *)

module Openrouter = struct
  let package = "@opencode/ai/providers/openrouter"
  let default_base_url = "https://openrouter.ai/api/v1"

  let referer_headers =
    [ ("HTTP-Referer", "https://opencode.ai/"); ("X-Title", "opencode") ]

  let resolve_base_url = function
    | None -> Some default_base_url
    | Some input when trim input = "" -> Some default_base_url
    | Some input -> gateway_url input ""

  let user_models_url base_url = base_url ^ "/models/user?output_modalities=all"

  (* Tolerant decode: one malformed entry cannot discard the list. *)
  let decode_user_models (json : Json.t) =
    match Json.find "data" json with
    | Some (Json.Array items) ->
        List.filter_map
          (fun item ->
            match Json.find "id" item with
            | Some (Json.String id) when id <> "" -> Some id
            | _ -> None)
          items
    | _ -> []

  (* Model transform: drop catalog models the account cannot use. *)
  let filter_allowed ~allowed model_ids =
    List.filter (fun id -> List.mem id allowed) model_ids
end

(* ---------- xai.ts ---------- *)

module Xai = struct
  let client_id = "b1a00492-073a-47ea-816f-4c329264a828"
  let issuer = "https://auth.x.ai/oauth2"
  let device_grant = "urn:ietf:params:oauth:grant-type:device_code"
  let scope = "openid profile email offline_access grok-cli:access api:access"
  let polling_safety_margin_ms = 3000

  let positive_seconds value fallback =
    if value > 0 then value else fallback
end

(* ---------- chatgpt.ts ---------- *)

module Chatgpt = struct
  let registration_client_id = "dynamic_agent_client"
  let agent_name = "OpenCode"
  let issuer = "https://auth.openai.com"
  let token_url = issuer ^ "/api/accounts/oauth/token"
  let revoke_url = issuer ^ "/api/accounts/oauth/revoke"
  let resource = "https://api.openai.com/v1"
  let token_sharing_scope = "chatgpt.tokens.use.direct"
  let host_id_storage_key = "chatgpt-agent-host-id"
  let expired_storage_key = "chatgpt-expired-clients"
end

(* ---------- gitlab.ts ---------- *)

module Gitlab = struct
  let bundled_client_id =
    "fd180700a8f9c5d5557aca231632dd0611a1135a3bb510a741d5a988a3394fa7"

  let legacy_client_id =
    "1d89f9fdb23ee96d4e603201f6861dab6e143c5c3c00469a018a2d94bdc03d4e"

  let gitlab_com_host = "gitlab.com"
  let oauth_scope = "api"
  let redirect_uri = "http://127.0.0.1:8080/callback"
  let discovery_timeout_s = 10

  let instance_url ~env = Option.value env ~default:"https://gitlab.com"

  let client_id ~env_override =
    match env_override with
    | Some value when trim value <> "" -> trim value
    | _ -> bundled_client_id
end

(* ---------- snowflake-cortex.ts ---------- *)

module Snowflake = struct
  let client_id = "LOCAL_APPLICATION"

  let normalize_account = function
    | Some account when trim account <> "" -> Some (trim account)
    | _ -> None

  let issuer account = "https://" ^ account ^ ".snowflakecomputing.com"

  let base_url account = issuer account ^ "/api/v2/cortex/v1"

  let env_token ~token ~pat =
    match token with Some _ -> token | None -> pat
end

(* ---------- poe.ts ---------- *)

module Poe = struct
  let client_id = "client_728290227fc048cc9262091a1ea197ea"
  let issuer = "https://poe.com"
  let token_url = "https://api.poe.com/token"
  let scope = "apikey:create"
  let max_expiry = 8_640_000_000_000_000

  let authorize_url ~redirect_uri ~challenge ~state =
    issuer ^ "/oauth/authorize?response_type=code&client_id=" ^ client_id
    ^ "&redirect_uri=" ^ redirect_uri ^ "&scope=" ^ scope
    ^ "&code_challenge=" ^ challenge
    ^ "&code_challenge_method=S256&state=" ^ state

  (* callbackError: state first, issuer only when present, error
     detail never echoes the state. *)
  let callback_error ~state ~param =
    if param "state" <> Some state then Some "Invalid OAuth state"
    else
      match param "iss" with
      | Some iss when iss <> issuer -> Some "Invalid OAuth issuer"
      | _ -> (
          match param "error" with
          | Some error ->
              let detail =
                match param "error_description" with
                | Some d when d <> "" -> d
                | _ -> error
              in
              Some
                (if contains_ci state detail then "Poe authorization failed"
                 else detail)
          | None -> (
              match param "code" with
              | Some code when trim code <> "" -> None
              | _ -> Some "Missing authorization code"))

  let cancelled ~state ~param =
    param "state" = Some state
    && (match param "iss" with None -> true | Some iss -> iss = issuer)
    && param "error" = Some "access_denied"

  let expires ~now_ms = function
    | None -> Ok max_expiry
    | Some seconds ->
        let expires = now_ms + (seconds * 1000) in
        if expires > max_expiry then Error "Invalid Poe API key expiry"
        else Ok expires

  let refresh_error = "Poe API key expired. Log in with Poe again."
end

(* ---------- databricks.ts / neon.ts / sap-ai-core.ts ---------- *)

module Databricks = struct
  (* The template adds its own scheme; tooling documents the host
     with one, so strip scheme and trailing slashes. *)
  let normalize_host host =
    let host = trim host in
    let host =
      if starts_with ~prefix:"https://" host then
        String.sub host 8 (String.length host - 8)
      else if starts_with ~prefix:"http://" host then
        String.sub host 7 (String.length host - 7)
      else host
    in
    strip_trailing_slashes host

  let substitute_host ~base_url ~host =
    if not (contains_ci "${DATABRICKS_HOST}" base_url) then base_url
    else
      let host = normalize_host host in
      let needle = "${DATABRICKS_HOST}" in
      let buf = Buffer.create (String.length base_url) in
      let rec go i =
        if i >= String.length base_url then ()
        else if
          i + String.length needle <= String.length base_url
          && String.sub base_url i (String.length needle) = needle
        then begin
          Buffer.add_string buf host;
          go (i + String.length needle)
        end
        else begin
          Buffer.add_char buf base_url.[i];
          go (i + 1)
        end
      in
      go 0;
      Buffer.contents buf

  (* Claude models cache only through explicit cache_control. *)
  let cache_format model_id =
    if contains_ci "claude" model_id then Some "anthropic" else None
end

module Sap = struct
  let env_names =
    [ "AICORE_SERVICE_KEY"; "AICORE_DEPLOYMENT_ID"; "AICORE_RESOURCE_GROUP" ]

  let factory_error package =
    "Package " ^ package ^ " provider factory export is not callable"
end

(* ---------- local.ts + ollama/lmstudio/vllm ---------- *)

type local_model = {
  id : string;
  name : string;
  family : string option;
  tools : bool;
  vision : bool;
  context : int option;
  decision : bool;
}

module Local = struct
  let request_timeout_s = 15
  let discovery_interval_s = 30
  let package = "@opencode/ai/providers/openai-compatible"
  let decision_package = "@opencode/ai/providers/openai-compatible/decisions"

  (* Configured baseURL root: strip the client suffix (default /v1). *)
  let root_of ~suffixes base_url =
    let root = strip_trailing_slashes (trim base_url) in
    List.fold_left
      (fun root suffix ->
        if ends_with ~suffix root then
          String.sub root 0 (String.length root - String.length suffix)
        else root)
      root suffixes
end

let json_string json key =
  match Json.find key json with Some (Json.String s) -> Some s | _ -> None

let json_int json key =
  match Json.find key json with
  | Some value -> Json.as_int value
  | None -> None

let json_bool json key =
  match Json.find key json with Some (Json.Bool b) -> Some b | _ -> None

let sort_models models =
  List.sort (fun a b -> String.compare a.id b.id) models

module Ollama = struct
  let origin = "http://127.0.0.1:11434"
  let strip_suffixes = [ "/v1"; "/api" ]

  (* /api/tags summaries; completion capability (from /api/show)
     decides inclusion, tools/vision/context come from show. *)
  let decode ~tags ~show =
    match Json.find "models" tags with
    | Some (Json.Array items) ->
        items
        |> List.filter_map (fun item ->
               match json_string item "model" with
               | Some model when model <> "" -> Some (model, item)
               | _ -> None)
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        |> List.filter_map (fun (model, item) ->
               match show model with
               | None -> None
               | Some info ->
                   let capabilities =
                     match Json.find "capabilities" info with
                     | Some (Json.Array caps) ->
                         List.filter_map Json.as_string caps
                     | _ -> []
                   in
                   if not (List.mem "completion" capabilities) then None
                   else
                     let family =
                       match Json.find "details" info with
                       | Some details -> json_string details "family"
                       | None -> (
                           match Json.find "details" item with
                           | Some details -> json_string details "family"
                           | None -> None)
                     in
                     let context =
                       match Json.find "model_info" info with
                       | Some (Json.Object fields) ->
                           List.find_map
                             (fun (key, value) ->
                               if ends_with ~suffix:".context_length" key then
                                 match Json.as_int value with
                                 | Some n when n > 0 -> Some n
                                 | _ -> None
                               else None)
                             fields
                       | _ -> None
                     in
                     Some
                       {
                         id = model;
                         name =
                           Option.value (json_string item "name") ~default:model;
                         family;
                         tools = List.mem "tools" capabilities;
                         vision = List.mem "vision" capabilities;
                         context;
                         decision = false;
                       })
    | _ -> []
end

module Lmstudio = struct
  let origin = "http://127.0.0.1:1234"
  let strip_suffixes = [ "/api/v1"; "/v1" ]

  let decode (json : Json.t) =
    match Json.find "models" json with
    | Some (Json.Array items) ->
        items
        |> List.filter_map (fun item ->
               match (json_string item "type", json_string item "key") with
               | Some kind, Some key
                 when (kind = "llm" || kind = "decision") && key <> "" ->
                   let capabilities = Json.find "capabilities" item in
                   let cap name =
                     match capabilities with
                     | Some caps -> json_bool caps name
                     | None -> None
                   in
                   let loaded_contexts =
                     match Json.find "loaded_instances" item with
                     | Some (Json.Array instances) ->
                         List.filter_map
                           (fun instance ->
                             match Json.find "config" instance with
                             | Some config -> json_int config "context_length"
                             | None -> None)
                           instances
                     | _ -> []
                   in
                   let context =
                     match loaded_contexts with
                     | [] -> json_int item "max_context_length"
                     | contexts -> Some (List.fold_left min max_int contexts)
                   in
                   Some
                     {
                       id = key;
                       name =
                         (match json_string item "display_name" with
                          | Some name when name <> "" -> name
                          | _ -> key);
                       family = json_string item "architecture";
                       tools = Option.value (cap "trained_for_tool_use") ~default:false;
                       vision =
                         (match cap "vision" with
                          | Some v -> v
                          | None ->
                              Option.value (json_bool item "has_vision_adapter")
                                ~default:false);
                       context;
                       decision = kind = "decision";
                     }
               | _ -> None)
        |> sort_models
    | _ -> []
end

module Vllm = struct
  let origin = "http://127.0.0.1:8000"

  let decode (json : Json.t) =
    match Json.find "data" json with
    | Some (Json.Array items) ->
        items
        |> List.filter_map (fun item ->
               match (json_string item "id", json_string item "owned_by") with
               | Some id, Some "vllm" when id <> "" ->
                   Some
                     {
                       id;
                       name = id;
                       family = None;
                       tools = false;
                       vision = false;
                       context = json_int item "max_model_len";
                       decision = false;
                     }
               | _ -> None)
        |> sort_models
    | _ -> []
end

(* ---------- gateways: litellm/portkey/kong/bifrost/modal ---------- *)

module Gateway_plugin = struct
  type spec = {
    provider_id : string;
    key_env : string list;
    base_url_env : string list;
    key_header : string option;
    default_root : string option;
    non_chat_markers : string list;
    max_pages : int option;
  }

  let litellm =
    {
      provider_id = "litellm";
      key_env = [ "LITELLM_API_KEY"; "LITELLM_PROXY_API_KEY" ];
      base_url_env = [ "LITELLM_BASE_URL"; "LITELLM_PROXY_URL" ];
      key_header = None;
      default_root = None;
      non_chat_markers = [];
      max_pages = None;
    }

  let portkey =
    {
      provider_id = "portkey";
      key_env = [ "PORTKEY_API_KEY" ];
      base_url_env = [ "PORTKEY_BASE_URL" ];
      key_header = Some "x-portkey-api-key";
      default_root = Some "https://api.portkey.ai";
      non_chat_markers =
        [ "embed"; "rerank"; "moderation"; "whisper"; "transcribe"; "tts";
          "dall-e"; "image-gen" ];
      max_pages = Some 50;
    }

  let kong =
    {
      provider_id = "kong";
      key_env = [ "KONG_API_KEY" ];
      base_url_env = [ "KONG_BASE_URL" ];
      key_header = Some "apikey";
      default_root = None;
      non_chat_markers = [];
      max_pages = None;
    }

  let bifrost =
    {
      provider_id = "bifrost";
      key_env = [ "BIFROST_API_KEY" ];
      base_url_env = [ "BIFROST_BASE_URL" ];
      key_header = Some "x-bf-vk";
      default_root = None;
      non_chat_markers =
        [ "embed"; "rerank"; "moderation"; "whisper"; "transcri"; "tts";
          "dall-e"; "image"; "audio"; "realtime"; "speech"; "container" ];
      max_pages = Some 20;
    }

  let is_chat_model spec id =
    not (List.exists (fun marker -> contains_ci marker id) spec.non_chat_markers)

  (* LiteLLM chat modes kept from deployment discovery. *)
  let litellm_chat_mode mode = mode = "chat" || mode = "responses"
end

module Modal = struct
  let env_name = "MODAL_PROXY_TOKEN"

  let models_cache_key ~connection_key ~fingerprint ~base_url =
    "modal:"
    ^ Option.value connection_key ~default:"env:MODAL_PROXY_TOKEN"
    ^ ":" ^ fingerprint ^ ":" ^ strip_trailing_slashes base_url
end

(* ---------- claude-agent ---------- *)

module Claude_agent = struct
  let provider_id = "claude-agent"
  let integration_name = "Claude Agent"
  let setup_url = "https://code.claude.com/docs/en/setup"
end

(* ---------- attribution.ts ---------- *)

module Attribution = struct
  type user_wins = All | Keys of string list

  type rule = {
    id : string;
    package : string;
    base_url : string option;
    headers : (string * string) list;
    user_wins : user_wins;
    configured_only : bool;
    active_only : bool;
  }

  let referer =
    [ ("HTTP-Referer", "https://opencode.ai/"); ("X-Title", "opencode") ]

  let openai_compatible = "@opencode/ai/providers/openai-compatible"

  let kilo =
    {
      id = "opencode.provider.kilo";
      package = openai_compatible;
      base_url = Some "https://api.kilo.ai/api/gateway";
      headers = referer;
      user_wins = Keys [];
      configured_only = false;
      active_only = false;
    }

  let zenmux =
    {
      id = "opencode.provider.zenmux";
      package = openai_compatible;
      base_url = Some "https://zenmux.ai/api/v1";
      headers = referer;
      user_wins = All;
      configured_only = false;
      active_only = false;
    }

  let nvidia =
    {
      id = "opencode.provider.nvidia";
      package = openai_compatible;
      base_url = Some "https://integrate.api.nvidia.com/v1";
      headers = referer @ [ ("X-BILLING-INVOKE-ORIGIN", "OpenCode") ];
      user_wins = Keys [ "X-BILLING-INVOKE-ORIGIN" ];
      configured_only = false;
      active_only = false;
    }

  let cerebras =
    {
      id = "opencode.provider.cerebras";
      package = "@opencode/ai/providers/cerebras";
      base_url = None;
      headers = [ ("X-Cerebras-3rd-Party-Integration", "opencode") ];
      user_wins = Keys [];
      configured_only = false;
      active_only = false;
    }

  let llmgateway =
    {
      id = "opencode.provider.llmgateway";
      package = openai_compatible;
      base_url = Some "https://api.llmgateway.io/v1";
      headers = referer @ [ ("X-Source", "opencode") ];
      user_wins = Keys [];
      configured_only = true;
      active_only = true;
    }

  let rules = [ kilo; zenmux; nvidia; cerebras; llmgateway ]

  let base_url_of (provider : Models_catalog.provider_info) =
    match provider.settings with
    | Some settings -> (
        match Json.find "baseURL" settings with
        | Some (Json.String url) -> Some url
        | _ -> None)
    | None -> None

  let matches ?configured rule (provider : Models_catalog.provider_info) =
    (not (rule.active_only && provider.activation = Models_catalog.Disabled))
    && provider.package = rule.package
    && (match rule.base_url with
        | None -> true
        | Some url -> base_url_of provider = Some url)
    && (match configured with
        | None -> true
        | Some ids -> List.mem provider.id ids)

  (* stamp: user-configured values stay for userWins headers (all of
     them when userWins is true); the rest are overwritten. *)
  let stamp rule current =
    let kept =
      match rule.user_wins with
      | All -> List.map fst rule.headers
      | Keys keys -> keys
    in
    let current = Option.value current ~default:[] in
    List.fold_left
      (fun headers (key, value) ->
        if List.mem key kept && List.mem_assoc key current then headers
        else
          List.map
            (fun (k, v) -> if k = key then (k, value) else (k, v))
            headers
          |> fun headers ->
          if List.mem_assoc key headers then headers
          else headers @ [ (key, value) ])
      current rule.headers

  let apply ?configured rule providers =
    List.map
      (fun (provider : Models_catalog.provider_info) ->
        if matches ?configured rule provider then
          { provider with headers = Some (stamp rule provider.headers) }
        else provider)
      providers
end

(* ---------- registry ---------- *)

let all =
  [
    plugin "opencode.provider.github.copilot" "github-copilot"
      [
        oauth_method ~method_id:"device" "Login with GitHub Copilot";
        env_method [ "COPILOT_GITHUB_TOKEN" ];
      ];
    plugin "opencode.provider.azure" "azure"
      [
        env_method [ "AZURE_API_KEY"; "AZURE_COGNITIVE_SERVICES_API_KEY" ];
        key_method "API key";
        external_method "azure-cli" "Microsoft Entra ID (Azure CLI)";
      ];
    {
      (plugin "opencode.provider.cloudflare.ai.gateway"
         "cloudflare-ai-gateway"
         [ key_method ~form:[ Cloudflare.account_field; Cloudflare.gateway_field ]
             "Gateway API token" ])
      with
      integration_id = "cloudflare-ai-gateway";
    };
    plugin "opencode.provider.cloudflare.workers.ai" "cloudflare-workers-ai"
      [
        env_method
          [ "CLOUDFLARE_API_KEY"; "CLOUDFLARE_WORKERS_AI_TOKEN";
            "CLOUDFLARE_API_TOKEN" ];
        key_method ~form:[ Cloudflare.account_field ] "API key";
      ];
    {
      (plugin "opencode.provider.openrouter" "openrouter"
         [ env_method [ "OPENROUTER_API_KEY" ]; key_method "API key" ])
      with
      discovery_path = Some "/models/user?output_modalities=all";
      default_base_url = Some Openrouter.default_base_url;
    };
    plugin "opencode.provider.xai" "xai"
      [
        oauth_method ~method_id:"device" "SuperGrok Subscription";
        key_method "Manually enter API Key";
      ];
    {
      (plugin "opencode.provider.chatgpt" "openai"
         [
           oauth_method ~method_id:"chatgpt-token-sharing"
             "Sign in with ChatGPT";
           oauth_method ~method_id:"chatgpt-browser"
             "Codex browser (legacy)";
           oauth_method ~method_id:"chatgpt-headless"
             "Codex device code (legacy)";
         ])
      with
      integration_id = "openai";
    };
    plugin "opencode.provider.digitalocean" "digitalocean"
      [ oauth_method "Login with DigitalOcean" ];
    plugin "opencode.provider.claude-agent" Claude_agent.provider_id
      [ external_method "claude-login" "Claude Agent" ];
    plugin "opencode.provider.gitlab" "gitlab"
      [
        oauth_method ~method_id:"pkce" "Login with GitLab (OAuth)";
        env_method [ "GITLAB_TOKEN" ];
      ];
    {
      (plugin "opencode.provider.ollama" "ollama" [ key_method "API key" ]) with
      discovery_path = Some "/api/tags";
      default_base_url = Some Ollama.origin;
    };
    {
      (plugin "opencode.provider.lmstudio" "lmstudio" [ key_method "API key" ])
      with
      discovery_path = Some "/api/v1/models";
      default_base_url = Some Lmstudio.origin;
    };
    {
      (plugin "opencode.provider.vllm" "vllm" [ key_method "API key" ]) with
      discovery_path = Some "/v1/models";
      default_base_url = Some Vllm.origin;
    };
    {
      (plugin "opencode.provider.litellm" "litellm"
         [
           oauth_method "Sign in with LiteLLM";
           key_method "LiteLLM API key";
           env_method Gateway_plugin.litellm.key_env;
         ])
      with
      discovery_path = Some "/v1/models";
    };
    {
      (plugin "opencode.provider.portkey" "portkey"
         [ key_method "Portkey API key"; env_method [ "PORTKEY_API_KEY" ] ])
      with
      default_base_url = Some "https://api.portkey.ai";
      key_header = Some "x-portkey-api-key";
    };
    {
      (plugin "opencode.provider.kong" "kong"
         [ key_method "Kong API key"; env_method [ "KONG_API_KEY" ] ])
      with
      key_header = Some "apikey";
    };
    {
      (plugin "opencode.provider.bifrost" "bifrost"
         [ key_method "Bifrost virtual key"; env_method [ "BIFROST_API_KEY" ] ])
      with
      key_header = Some "x-bf-vk";
    };
    plugin "opencode.provider.databricks" "databricks"
      [ env_method [ "DATABRICKS_TOKEN" ] ];
    plugin "opencode.provider.neon" "neon"
      [ env_method [ "NEON_AI_GATEWAY_TOKEN" ] ];
    plugin "opencode.provider.modal" "modal"
      [ env_method [ Modal.env_name ]; key_method "API key" ];
    plugin "opencode.provider.poe" "poe"
      [ oauth_method "Login with Poe (browser)" ];
    plugin "opencode.provider.sap.ai.core" "sap-ai-core"
      [ env_method [ "AICORE_SERVICE_KEY" ] ];
    plugin "opencode.provider.snowflake.cortex" "snowflake-cortex"
      [
        key_method "Paste PAT or bearer token";
        env_method [ "SNOWFLAKE_CORTEX_TOKEN"; "SNOWFLAKE_CORTEX_PAT" ];
        oauth_method "Login with Snowflake (External Browser)";
      ];
  ]

let find provider_id = List.find_opt (fun p -> p.provider_id = provider_id) all

let env_names provider_id =
  match find provider_id with
  | None -> []
  | Some plugin ->
      List.concat_map
        (fun m -> if m.kind = Env then m.env_names else [])
        plugin.methods
