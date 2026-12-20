(* Oracle driver for variant: supports() and resolve() over a case
   matrix. Support spec mini-language shared with the SLA harness:
   ";" separated items: E (Effort None), E:a,b,c, T, B:min:max
   (empty bound = None). *)

let parse_support spec =
  let parse_one item =
    if item = "T" then Variant.Toggle
    else if item = "E" then Variant.Effort None
    else if String.length item > 2 && String.sub item 0 2 = "E:" then
      Variant.Effort (Some (String.split_on_char ',' (String.sub item 2 (String.length item - 2))))
    else if String.length item > 2 && String.sub item 0 2 = "B:" then
      match String.split_on_char ':' (String.sub item 2 (String.length item - 2)) with
      | [ lo; hi ] ->
          Variant.Budget_tokens
            {
              min = (if lo = "" then None else Some (int_of_string lo));
              max = (if hi = "" then None else Some (int_of_string hi));
            }
      | _ -> Variant.Toggle
    else Variant.Toggle
  in
  if spec = "" then [] else List.map parse_one (String.split_on_char ';' spec)

let dump_support = function
  | Variant.Effort None -> "E(-)"
  | Variant.Effort (Some values) -> "E(" ^ String.concat "," values ^ ")"
  | Variant.Toggle -> "T"
  | Variant.Budget_tokens { min; max } ->
      let show = function None -> "-" | Some n -> string_of_int n in
      "B(" ^ show min ^ "," ^ show max ^ ")"

let dump_json = function None -> "-" | Some j -> Json.to_string j

let case label provider_id id model_id package limit spec =
  Printf.printf "== %s\n" label;
  let model : Variant.model =
    { provider_id; id; model_id; package; limit_output = limit }
  in
  let supports = parse_support spec in
  let variants = Variant.resolve ~supports model in
  List.iter
    (fun (v : Variant.variant) ->
      Printf.printf "v %s s=%s b=%s\n" v.id (dump_json v.settings) (dump_json v.body))
    variants

let supports_case label json_text =
  Printf.printf "== %s\n" label;
  let reasoning =
    match Json.parse json_text with Ok j -> j | Error _ -> Json.Null
  in
  let supports = Variant.supports reasoning in
  Printf.printf "sup [%s]\n" (String.concat ";" (List.map dump_support supports))

let pkg name = Some ("@opencode/ai/providers/" ^ name)

let () =
  (* supports() *)
  supports_case "sup_empty" "{}";
  supports_case "sup_unsupported" {|{"supported":false,"toggle":true}|};
  supports_case "sup_toggle" {|{"supported":true,"toggle":true}|};
  supports_case "sup_effort" {|{"supported":true,"effort":["default","low","high",3,null]}|};
  supports_case "sup_budget" {|{"supported":true,"budget":{"min":100,"max":2000}}|};
  supports_case "sup_budget_float" {|{"supported":true,"budget":{"min":1.5,"max":2000.0}}|};
  supports_case "sup_budget_nonobj" {|{"supported":true,"budget":5}|};
  supports_case "sup_all" {|{"supported":true,"toggle":true,"effort":["low"],"budget":{}}|};
  supports_case "sup_effort_empty" {|{"supported":true,"effort":[]}|};
  supports_case "sup_effort_nonarray" {|{"supported":true,"effort":"high"}|};
  supports_case "sup_nonobj" {|"x"|};
  supports_case "sup_supported_string" {|{"supported":"yes","toggle":true}|};
  (* resolve: package dispatch *)
  case "pkg_none" "openai" "gpt-5" None None 8000 "E";
  case "pkg_unknown" "openai" "gpt-5" None (Some "aisdk:nope") 8000 "E";
  case "pkg_opencode_root" "openai" "gpt-5" None (pkg "opencode") 8000 "E";
  case "openai_chat" "openai" "gpt-5" None (pkg "openai/chat") 8000 "E";
  case "openai_chat_values" "openai" "gpt-5" None (pkg "openai/chat") 8000 "E:minimal,high";
  case "openai_chat_toggle" "openai" "gpt-5" None (pkg "openai/chat") 8000 "T";
  case "openai_responses" "openai" "gpt-5" None (pkg "openai/responses") 8000 "E";
  case "openai_responses_toggle_effort" "openai" "gpt-5" None (pkg "openai/responses") 8000 "T;E:low,high";
  case "openai_responses_toggle_budget" "openai" "gpt-5" None (pkg "openai/responses") 8000 "T;B::";
  case "azure_responses" "azure" "gpt-5" None (pkg "azure/responses") 8000 "E";
  case "anthropic_opus46" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 32000 "E";
  case "anthropic_opus45" "anthropic" "claude-opus-4-5" None (pkg "anthropic") 32000 "E";
  case "anthropic_opus45_small" "anthropic" "claude-opus-4-5" None (pkg "anthropic") 1000 "E";
  case "anthropic_sonnet37" "anthropic" "claude-3-7-sonnet" None (pkg "anthropic") 8000 "E";
  case "anthropic_sonnet37_toggle" "anthropic" "claude-3-7-sonnet" None (pkg "anthropic") 8000 "T";
  case "anthropic_fable" "anthropic" "claude-fable-5" None (pkg "anthropic") 32000 "E:none,low";
  case "anthropic_fable_toggle" "anthropic" "claude-fable-5" None (pkg "anthropic") 32000 "T";
  case "anthropic_mythos_preview" "anthropic" "claude-mythos-preview" None (pkg "anthropic") 32000 "T";
  case "anthropic_budget" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 32000 "B:1024:";
  case "anthropic_budget_big" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 100000 "B::";
  case "anthropic_budget_zero" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 1 "B::";
  case "anthropic_version_first" "anthropic" "claude-4-6-opus" None (pkg "anthropic") 32000 "E";
  case "anthropic_dot_version" "anthropic" "claude-sonnet-4.5" None (pkg "anthropic") 32000 "E";
  case "anthropic_no_family" "anthropic" "claude-instant" None (pkg "anthropic") 8000 "E";
  case "anthropic_haiku45" "anthropic" "claude-haiku-4-5" None (pkg "anthropic") 8000 "T";
  case "anthropic_opus47" "anthropic" "claude-opus-4-7" None (pkg "anthropic") 32000 "E";
  case "anthropic_effort_none_value" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 32000 "E:none,high";
  case "google_gemini" "google" "gemini-2.5-pro" None (pkg "google") 8000 "E";
  case "google_gemini_toggle" "google" "gemini-2.5-pro" None (pkg "google") 8000 "T";
  case "google_gemini_budget" "google" "gemini-2.5-pro" None (pkg "google") 8000 "B:128:4096";
  case "google_interactions" "google" "gemini-3-pro" None (pkg "google/interactions") 8000 "T";
  case "google_interactions_mixed" "google" "gemini-3-pro" None (pkg "google/interactions") 8000 "T;B::";
  case "google_interactions_effort" "google" "gemini-3-pro" None (pkg "google/interactions") 8000 "E:low,high";
  case "google_images" "google" "gemini-image" None (pkg "google/images") 8000 "T";
  case "vertex_chat_deepseek" "google-vertex" "deepseek-v3" None (pkg "google-vertex/chat") 8000 "T";
  case "vertex_chat_other" "google-vertex" "gemini-2.5" None (pkg "google-vertex/chat") 8000 "T";
  case "vertex_responses" "google-vertex" "gemini-2.5" None (pkg "google-vertex/responses") 8000 "E";
  case "mistral_chat" "mistral" "mistral-large" None (pkg "mistral") 8000 "E";
  case "bedrock_claude" "amazon-bedrock" "anthropic.claude-opus-4-6" None (pkg "amazon-bedrock") 32000 "E";
  case "bedrock_claude_manual" "amazon-bedrock" "anthropic.claude-3-7-sonnet" None (pkg "amazon-bedrock") 8000 "E:low";
  case "bedrock_claude_toggle" "amazon-bedrock" "anthropic.claude-opus-4-6" None (pkg "amazon-bedrock") 32000 "T";
  case "bedrock_claude_budget" "amazon-bedrock" "anthropic.claude-opus-4-6" None (pkg "amazon-bedrock") 32000 "B::";
  case "bedrock_gptoss" "amazon-bedrock" "openai.gpt-oss-120b" None (pkg "amazon-bedrock") 8000 "E:low";
  case "bedrock_openai" "amazon-bedrock" "openai.gpt-5" None (pkg "amazon-bedrock") 8000 "E:low";
  case "bedrock_xai" "amazon-bedrock" "xai.grok-4" None (pkg "amazon-bedrock") 8000 "E:low";
  case "bedrock_nova" "amazon-bedrock" "amazon.nova-pro" None (pkg "amazon-bedrock") 8000 "E:low";
  case "bedrock_nova_toggle" "amazon-bedrock" "amazon.nova-pro" None (pkg "amazon-bedrock") 8000 "T";
  case "bedrock_nova_budget" "amazon-bedrock" "amazon.nova-pro" None (pkg "amazon-bedrock") 8000 "B:100:1000";
  case "cohere_toggle" "cohere" "command-a" None (pkg "cohere") 8000 "T";
  case "cohere_effort" "cohere" "command-a" None (pkg "cohere") 8000 "E";
  case "cohere_budget" "cohere" "command-a" None (pkg "cohere") 8000 "B:50:500";
  case "cohere_chat_api" "cohere" "command-a" None (pkg "cohere/chat") 8000 "E:low";
  case "alibaba_chat" "alibaba" "qwen3-max" None (pkg "alibaba") 8000 "E";
  case "alibaba_chat_glm" "alibaba" "glm-4.6" None (pkg "alibaba") 8000 "E";
  case "alibaba_chat_none" "alibaba" "qwen3-max" None (pkg "alibaba") 8000 "E:none,low";
  case "alibaba_chat_thinking_fixed" "alibaba" "qwen3-thinking" None (pkg "alibaba") 8000 "E";
  case "alibaba_chat_thinking_values" "alibaba" "qwen3-thinking" None (pkg "alibaba") 8000 "E:low";
  case "alibaba_toggle" "alibaba" "qwen3-max" None (pkg "alibaba") 8000 "T";
  case "alibaba_budget" "alibaba" "qwen3-max" None (pkg "alibaba") 100000 "B::";
  case "alibaba_messages" "alibaba" "qwen3-max" None (pkg "alibaba/messages") 8000 "E";
  case "alibaba_messages_toggle" "alibaba" "qwen3-max" None (pkg "alibaba/messages") 8000 "T";
  case "alibaba_messages_budget" "alibaba" "qwen3-max" None (pkg "alibaba/messages") 8000 "B::";
  case "baseten_glm52" "baseten" "glm-5.2" None (pkg "baseten") 8000 "E:none,low";
  case "baseten_deepseek" "baseten" "deepseek-v4-pro-0813" None (pkg "baseten") 8000 "E:none,low";
  case "baseten_plain" "baseten" "llama-4" None (pkg "baseten") 8000 "E";
  case "baseten_toggle" "baseten" "llama-4" None (pkg "baseten") 8000 "T";
  case "cloudflare_openai" "cloudflare-ai-gateway" "openai/gpt-5" None (pkg "cloudflare-ai-gateway") 8000 "E";
  case "cloudflare_anthropic" "cloudflare-ai-gateway" "anthropic/claude-opus-4-6" None (pkg "cloudflare-ai-gateway") 32000 "E";
  case "cloudflare_other" "cloudflare-ai-gateway" "meta/llama" None (pkg "cloudflare-ai-gateway") 8000 "E";
  case "workers_ai" "cloudflare-workers-ai" "@cf/meta/llama" None (pkg "cloudflare-workers-ai") 8000 "E:none,low";
  case "workers_ai_toggle" "cloudflare-workers-ai" "@cf/meta/llama" None (pkg "cloudflare-workers-ai") 8000 "T";
  case "deepinfra_kimi27" "deepinfra" "moonshotai/Kimi-K2.7-Code" None (pkg "deepinfra") 8000 "E";
  case "deepinfra_toggle" "deepinfra" "meta/llama" None (pkg "deepinfra") 8000 "T";
  case "deepinfra_effort" "deepinfra" "meta/llama" None (pkg "deepinfra") 8000 "E:low";
  case "deepseek_chat" "deepseek" "deepseek-chat" None (pkg "deepseek") 8000 "E";
  case "deepseek_chat_none" "deepseek" "deepseek-chat" None (pkg "deepseek") 8000 "E:none,high";
  case "deepseek_toggle" "deepseek" "deepseek-chat" None (pkg "deepseek") 8000 "T";
  case "digitalocean_responses" "digitalocean" "gpt-5" None (pkg "digitalocean/responses") 8000 "E";
  case "minimax_m2" "minimax" "MiniMax-M2" None (pkg "minimax/messages") 8000 "T";
  case "minimax_m27" "minimax" "MiniMax-M2.7" None (pkg "minimax/messages") 8000 "E";
  case "minimax_m3" "minimax" "MiniMax-M3" None (pkg "minimax/messages") 8000 "T";
  case "minimax_m3_effort_values" "minimax" "MiniMax-M3" None (pkg "minimax/messages") 8000 "E:low";
  case "moonshot_k26_toggle" "moonshotai" "kimi-k2.6" None (pkg "moonshotai") 8000 "T";
  case "moonshot_k26_effort_none" "moonshotai" "kimi-k2.6" None (pkg "moonshotai") 8000 "E";
  case "moonshot_k26_values" "moonshotai" "kimi-k2.6" None (pkg "moonshotai") 8000 "E:low";
  case "moonshot_k27_fixed" "moonshotai" "kimi-k2.7-code" None (pkg "moonshotai") 8000 "E";
  case "moonshot_k3" "moonshotai" "kimi-k3" None (pkg "moonshotai") 8000 "E";
  case "moonshot_messages_k2" "moonshotai" "kimi-k2" None (pkg "moonshotai/messages") 8000 "E";
  case "moonshot_messages_other" "moonshotai" "moonshot-v1" None (pkg "moonshotai/messages") 8000 "E";
  case "openai_compatible_nvidia" "nvidia" "qwen3" None (pkg "openai-compatible") 8000 "E";
  case "openai_compatible_other" "togetherai" "llama" None (pkg "openai-compatible") 8000 "E";
  case "nvidia_deepseek_v4_toggle" "nvidia" "deepseek-v4" None (pkg "openai-compatible") 8000 "T";
  case "nvidia_deepseek_v4_effort" "nvidia" "deepseek-v4" None (pkg "openai-compatible") 8000 "E";
  case "nvidia_kimi26" "nvidia" "kimi-k2.6" None (pkg "openai-compatible") 8000 "E:low";
  case "nvidia_kimi_k3" "nvidia" "kimi-k3" None (pkg "openai-compatible") 8000 "E";
  case "nvidia_minimax_m3" "nvidia" "minimax-m3" None (pkg "openai-compatible") 8000 "E:low";
  case "nvidia_glm" "nvidia" "glm-4.6" None (pkg "openai-compatible") 8000 "E:low";
  case "nvidia_qwen_budget" "nvidia" "qwen3" None (pkg "openai-compatible") 8000 "B:100:2000";
  case "nvidia_qwen_toggle" "nvidia" "qwen3" None (pkg "openai-compatible") 8000 "T";
  case "nvidia_plain_effort" "nvidia" "llama" None (pkg "openai-compatible") 8000 "E:low";
  case "openrouter_chat" "openrouter" "openai/gpt-5" None (pkg "openrouter") 8000 "E";
  case "openrouter_toggle" "openrouter" "openai/gpt-5" None (pkg "openrouter") 8000 "T";
  case "openrouter_budget" "openrouter" "openai/gpt-5" None (pkg "openrouter") 8000 "B::";
  case "venice_chat" "venice" "llama" None (pkg "venice") 8000 "T";
  case "venice_effort" "venice" "llama" None (pkg "venice") 8000 "E";
  case "xai_responses" "xai" "grok-4" None (pkg "xai") 8000 "E";
  case "zai_glm52" "zai" "glm-5.2" None (pkg "zai") 8000 "E";
  case "zai_glm53" "zai" "glm-5.3" None (pkg "zai") 8000 "E";
  case "zai_glm46_toggle" "zai" "glm-4.6" None (pkg "zai") 8000 "T";
  case "zai_glm46_effort_none" "zai" "glm-4.6" None (pkg "zai") 8000 "E";
  case "zai_glm46_values" "zai" "glm-4.6" None (pkg "zai") 8000 "E:minimal,high";
  case "zai_no_version" "zai" "glm" None (pkg "zai") 8000 "E";
  case "zai_coding_plan" "zai-coding-plan" "glm-4.6" None (pkg "zai-coding-plan") 8000 "T";
  case "zai_messages_forced" "zai-coding-plan" "glm-5.3" None (pkg "zai-coding-plan/messages") 8000 "E";
  case "zai_messages_forced_toggle" "zai-coding-plan" "glm-5.3" None (pkg "zai-coding-plan/messages") 8000 "T";
  case "zai_messages_plain" "zai-coding-plan" "glm-4.6" None (pkg "zai-coding-plan/messages") 8000 "T";
  case "vercel_chat" "vercel-ai-gateway" "meta/llama" None (pkg "vercel-ai-gateway/chat") 8000 "E:low";
  case "vercel_chat_toggle" "vercel-ai-gateway" "meta/llama" None (pkg "vercel-ai-gateway/chat") 8000 "T";
  case "vercel_chat_budget" "vercel-ai-gateway" "meta/llama" None (pkg "vercel-ai-gateway/chat") 8000 "B::";
  case "vercel_chat_budget_alibaba" "vercel-ai-gateway" "alibaba/qwen" None (pkg "vercel-ai-gateway/chat") 100000 "B::";
  case "vercel_messages_anthropic" "vercel-ai-gateway" "anthropic/claude-opus-4-6" None (pkg "vercel-ai-gateway/messages") 32000 "E";
  case "vercel_messages_other" "vercel-ai-gateway" "meta/llama" None (pkg "vercel-ai-gateway/messages") 8000 "T";
  case "vercel_responses_gpt" "vercel-ai-gateway" "openai/gpt-5" None (pkg "vercel-ai-gateway/responses") 8000 "E";
  case "vercel_responses_other" "vercel-ai-gateway" "meta/llama" None (pkg "vercel-ai-gateway/responses") 8000 "E";
  case "vercel_gateway_root_gpt" "vercel-ai-gateway" "openai/gpt-5" None (pkg "vercel-ai-gateway") 8000 "E";
  case "vercel_gateway_root_grok" "vercel-ai-gateway" "spacexai/grok-4" None (pkg "vercel-ai-gateway") 8000 "E";
  case "vercel_gateway_root_anthropic" "vercel-ai-gateway" "anthropic/claude-opus-4-6" None (pkg "vercel-ai-gateway") 32000 "E";
  case "aisdk_venice" "venice" "llama" None (Some "aisdk:venice-ai-sdk-provider") 8000 "T";
  case "aisdk_gateway" "vercel-ai-gateway" "openai/gpt-5" None (Some "aisdk:@ai-sdk/gateway") 8000 "E";
  case "aisdk_sap_anthropic" "sap" "anthropic-claude" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 32000 "E:low";
  case "aisdk_sap_gemini" "sap" "gemini-2.5" None (Some "aisdk:@jerome-benoit/sap-ai-provider") 8000 "T";
  case "aisdk_sap_nova" "sap" "amazon--nova-pro" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "E:low";
  case "aisdk_sap_cohere_toggle" "sap" "cohere-command" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "T";
  case "aisdk_sap_plain" "sap" "llama" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "E:low";
  case "aisdk_sap_plain_toggle" "sap" "llama" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "T";
  case "aisdk_sap_budget_anthropic" "sap" "anthropic-claude" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 32000 "B::";
  case "aisdk_sap_budget_gemini" "sap" "gemini-2.5" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "B::";
  case "aisdk_sap_budget_cohere" "sap" "cohere-command" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "B::";
  case "aisdk_sap_budget_other" "sap" "llama" None (Some "aisdk:@jerome-benoit/sap-ai-provider-v2") 8000 "B::";
  case "aisdk_gitlab_claude" "gitlab" "claude-opus-4-6" None (Some "aisdk:gitlab-ai-provider") 32000 "E";
  case "aisdk_gitlab_claude_manual" "gitlab" "claude-3-7-sonnet" None (Some "aisdk:gitlab-ai-provider") 8000 "E";
  case "aisdk_gitlab_claude_toggle" "gitlab" "claude-opus-4-6" None (Some "aisdk:gitlab-ai-provider") 32000 "T";
  case "aisdk_gitlab_claude_manual_toggle" "gitlab" "claude-3-7-sonnet" None (pkg "anthropic") 8000 "T";
  case "aisdk_gitlab_gpt" "gitlab" "gpt-5" None (Some "aisdk:gitlab-ai-provider") 8000 "E:low";
  case "aisdk_gitlab_duo" "gitlab" "duo-workflow-x" None (Some "aisdk:gitlab-ai-provider") 8000 "E";
  case "aisdk_gitlab_other" "gitlab" "llama" None (Some "aisdk:gitlab-ai-provider") 8000 "E";
  case "model_id_override" "anthropic" "custom" (Some "claude-opus-4-6") (pkg "anthropic") 32000 "E";
  case "dedupe_none" "openai" "gpt-5" None (pkg "openai/responses") 8000 "T;E:none,low";
  case "empty_supports" "openai" "gpt-5" None (pkg "openai/chat") 8000 "";
  case "budget_only_no_toggle" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 32000 "B:2000:3000";
  case "effort_dup_ids" "openai" "gpt-5" None (pkg "openai/chat") 8000 "E:low,low,high";
  case "budget_min_gt_max" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 32000 "B:5000:100";
  case "budget_negative" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 32000 "B:-5:-1";
  case "limit_zero" "anthropic" "claude-opus-4-6" None (pkg "anthropic") 0 "B::";
  case "limit_negative" "anthropic" "claude-opus-4-6" None (pkg "anthropic") (0 - 100) "B::";
  Printf.printf "== done\n"
