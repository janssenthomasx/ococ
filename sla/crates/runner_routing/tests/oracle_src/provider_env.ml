(* Real lib/provider_env.ml known-names table + lookup. *)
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
          "AZURE_API_KEY"; "AZURE_COGNITIVE_SERVICES_API_KEY";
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
      Some
        [
          "CLOUDFLARE_API_KEY"; "CLOUDFLARE_WORKERS_AI_TOKEN";
          "CLOUDFLARE_API_TOKEN";
        ]
  | "snowflake-cortex" -> Some [ "SNOWFLAKE_CORTEX_TOKEN"; "SNOWFLAKE_CORTEX_PAT" ]
  | _ -> None

let env_names ?configured provider_id =
  match configured with
  | Some names -> names
  | None -> (
      match known_env_names provider_id with Some names -> names | None -> [])

let lookup ~getenv names =
  Rrlog.logf "call.provider_env.lookup names=[%s]" (Rrlog.list_s names);
  let rec go = function
    | [] -> None
    | name :: rest -> (
        match getenv name with
        | Some value when value <> "" -> Some (name, value)
        | _ -> go rest)
  in
  go names
