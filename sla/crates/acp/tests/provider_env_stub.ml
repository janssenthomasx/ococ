let known_env_names = function
  | "opencode" -> Some ["OPENCODE_API_KEY"] | "anthropic" -> Some ["ANTHROPIC_API_KEY"] | "openai" -> Some ["OPENAI_API_KEY"]
  | "google" -> Some ["GOOGLE_API_KEY";"GOOGLE_GENERATIVE_AI_API_KEY";"GEMINI_API_KEY"]
  | "github-copilot" -> Some ["COPILOT_GITHUB_TOKEN"]
  | "azure" -> Some ["AZURE_API_KEY";"AZURE_COGNITIVE_SERVICES_API_KEY";"AZURE_OPENAI_API_KEY"]
  | "alibaba" -> Some ["DASHSCOPE_API_KEY";"ALIBABA_API_KEY"] | "mistral" -> Some ["MISTRAL_API_KEY"]
  | "xai" -> Some ["XAI_API_KEY"] | "meta" -> Some ["META_API_KEY"] | "deepseek" -> Some ["DEEPSEEK_API_KEY"]
  | "bifrost" -> Some ["BIFROST_API_KEY"] | "kong" -> Some ["KONG_API_KEY"]
  | "litellm" -> Some ["LITELLM_API_KEY";"LITELLM_PROXY_API_KEY"] | "portkey" -> Some ["PORTKEY_API_KEY"]
  | "groq" -> Some ["GROQ_API_KEY"] | "openrouter" -> Some ["OPENROUTER_API_KEY"]
  | _ -> None
let credential_env_names provider_id catalog_names = match known_env_names provider_id with Some n -> n | None -> catalog_names
let lookup ~getenv names = let rec go = function [] -> None | name::rest -> (match getenv name with Some v when v<>"" -> Some (name,v) | _ -> go rest) in go names
let getenv name = Sys.getenv_opt name
let env_names ?configured:_ provider_id = match known_env_names provider_id with Some n -> n | None -> []
