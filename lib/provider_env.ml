(* Provider environment variables and config field names, mirroring
   opencode. Provider env lists come from the models.dev snapshot
   (packages/core/src/models-dev/snapshot.txt, SourceProvider.env in
   packages/core/src/models-dev.ts) and the provider plugins under
   packages/core/src/plugin/provider/. A configured provider may
   override the list with providers.<id>.env in config
   (packages/schema/src/config/provider.ts, applied in
   packages/core/src/config/plugin/provider.ts). No default provider
   or model is invented here: config model is optional in the
   original (packages/schema/src/config.ts). *)

let config_model_field = "model"

let config_providers_field = "providers"

let provider_env_field = "env"

(* providers.<id>.settings.apiKey, read by
   packages/core/src/plugin/provider/configured.ts. *)
let provider_settings_api_key_field = "settings.apiKey"

let known_env_names = function
  | "opencode" -> Some [ "OPENCODE_API_KEY" ]
  | "anthropic" -> Some [ "ANTHROPIC_API_KEY" ]
  | "openai" -> Some [ "OPENAI_API_KEY" ]
  | "google" ->
      Some [ "GOOGLE_API_KEY"; "GOOGLE_GENERATIVE_AI_API_KEY"; "GEMINI_API_KEY" ]
  | "google-vertex" -> Some [ "GOOGLE_VERTEX_API_KEY" ]
  | "github-copilot" -> Some [ "COPILOT_GITHUB_TOKEN" ]
  | "azure" ->
      Some
        [
          "AZURE_API_KEY";
          "AZURE_COGNITIVE_SERVICES_API_KEY";
          "AZURE_OPENAI_API_KEY";
        ]
  | "amazon-bedrock" -> Some [ "AWS_BEARER_TOKEN_BEDROCK" ]
  | "cloudflare-ai-gateway" -> Some [ "CLOUDFLARE_API_TOKEN"; "CF_AIG_TOKEN" ]
  | "alibaba" -> Some [ "DASHSCOPE_API_KEY"; "ALIBABA_API_KEY" ]
  | "openrouter" -> Some [ "OPENROUTER_API_KEY" ]
  | "groq" -> Some [ "GROQ_API_KEY" ]
  | "mistral" -> Some [ "MISTRAL_API_KEY" ]
  | "xai" -> Some [ "XAI_API_KEY" ]
  | "meta" -> Some [ "META_API_KEY" ]
  | "deepseek" -> Some [ "DEEPSEEK_API_KEY" ]
  | "bifrost" -> Some [ "BIFROST_API_KEY" ]
  | "kong" -> Some [ "KONG_API_KEY" ]
  | "litellm" -> Some [ "LITELLM_API_KEY"; "LITELLM_PROXY_API_KEY" ]
  | "portkey" -> Some [ "PORTKEY_API_KEY" ]
  | "databricks" -> Some [ "DATABRICKS_TOKEN" ]
  | "neon" -> Some [ "NEON_AI_GATEWAY_TOKEN" ]
  | "cloudflare-workers-ai" ->
      Some [ "CLOUDFLARE_API_KEY"; "CLOUDFLARE_WORKERS_AI_TOKEN"; "CLOUDFLARE_API_TOKEN" ]
  | "snowflake-cortex" -> Some [ "SNOWFLAKE_CORTEX_TOKEN"; "SNOWFLAKE_CORTEX_PAT" ]
  | _ -> None

(* Configured providers.<id>.env replaces the built-in list, matching
   config/plugin/provider.ts which registers the configured names as
   the env auth method. *)
let env_names ?configured provider_id =
  match configured with
  | Some names -> names
  | None -> (
      match known_env_names provider_id with Some names -> names | None -> [])

(* Secret lookup names: the provider plugin's env method overrides
   the models.dev catalog list, whose entries include setup values
   (resource name, project, region, host) that must never be sent
   as the credential (models-dev.ts plugin override). Providers
   without a known override keep the catalog list. *)
let credential_env_names provider_id catalog_names =
  match known_env_names provider_id with
  | Some names -> names
  | None -> catalog_names

(* The original treats an empty value as unset: integration.ts filters
   on process.env[name] being truthy and discovery.ts picks the first
   truthy value. *)
let lookup ~getenv names =
  let rec go = function
    | [] -> None
    | name :: rest -> (
        match getenv name with
        | Some value when value <> "" -> Some (name, value)
        | _ -> go rest)
  in
  go names

let present_names ~getenv names =
  List.filter
    (fun name -> match getenv name with Some value -> value <> "" | None -> false)
    names

let getenv name = Sys.getenv_opt name

(* Config model selection: the short string form of
   ConfigModel.Selection (packages/schema/src/config/model.ts), parsed
   with Model.Ref.parse. Absent config model stays absent. *)
let configured_model = function
  | None -> Ok None
  | Some text -> (
      match Model_ref.parse text with
      | Ok ref -> Ok (Some ref)
      | Error message -> Error message)
