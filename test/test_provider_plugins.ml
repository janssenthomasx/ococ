(* Ported cases from packages/core/test/plugin/provider-*.test.ts
   (pure decisions; the Effect/HTTP harness cases stay upstream). *)
open Ocaml_opencode_lib
module P = Provider_plugins

let check name cond = if not cond then failwith ("failed: " ^ name)

let () =
  (* registry coverage *)
  check "plugin count" (List.length P.all >= 22);
  List.iter
    (fun id -> check ("registered " ^ id) (P.find id <> None))
    [
      "github-copilot"; "azure"; "cloudflare-ai-gateway";
      "cloudflare-workers-ai"; "openrouter"; "xai"; "openai"; "claude-agent";
      "gitlab"; "ollama"; "lmstudio"; "vllm"; "litellm"; "portkey"; "kong";
      "bifrost"; "databricks"; "neon"; "modal"; "poe"; "sap-ai-core";
      "snowflake-cortex";
    ];
  check "neon env" (P.env_names "neon" = [ "NEON_AI_GATEWAY_TOKEN" ]);
  check "databricks env" (P.env_names "databricks" = [ "DATABRICKS_TOKEN" ]);
  check "workers env order"
    (P.env_names "cloudflare-workers-ai"
     = [ "CLOUDFLARE_API_KEY"; "CLOUDFLARE_WORKERS_AI_TOKEN";
         "CLOUDFLARE_API_TOKEN" ]);
  (* gateway.ts *)
  check "gateway url strips suffix/query"
    (P.gateway_url " https://gw.example.com/v1/?x=1 " "/v1"
     = Some "https://gw.example.com");
  check "gateway url rejects ftp" (P.gateway_url "ftp://x" "" = None);
  let catalogs, candidates = P.catalog_search ~self:"portkey" "gemini/gemini-2.5-pro" in
  check "catalog alias gemini->google" (List.hd catalogs = "google");
  check "catalog candidates" (candidates = [ "gemini/gemini-2.5-pro"; "gemini-2.5-pro" ]);
  let catalogs, _ = P.catalog_search ~self:"litellm" "@team/gpt-5" in
  check "portkey slug names no catalog" (not (List.mem "team" catalogs));
  (* github-copilot *)
  check "copilot enterprise base"
    (P.Copilot.base_url (Some "https://company.ghe.com/")
     = "https://copilot-api.company.ghe.com");
  check "copilot account endpoint wins"
    (P.Copilot.base_url_of_metadata ~api_endpoint:(Some "https://api.individual.githubcopilot.com/")
       ~enterprise_url:None
     = "https://api.individual.githubcopilot.com");
  check "copilot entitlement ok"
    (P.Copilot.entitlement_error ~chat_enabled:true ~can_signup_for_limited:false = None);
  check "copilot entitlement signup"
    (match P.Copilot.entitlement_error ~chat_enabled:false ~can_signup_for_limited:true with
     | Some msg -> P.contains_ci "not signed up" msg
     | None -> false);
  check "copilot entitlement seat"
    (match P.Copilot.entitlement_error ~chat_enabled:false ~can_signup_for_limited:false with
     | Some msg -> P.contains_ci "active Copilot subscription" msg
     | None -> false);
  let headers =
    P.Copilot.request_headers ~token:"t" ~user_agent:"ua" ~agent:true
      ~vision:true ~existing_initiator:false
  in
  check "copilot headers"
    (List.assoc_opt "Openai-Intent" headers = Some "conversation-edits"
     && List.assoc_opt "x-initiator" headers = Some "agent"
     && List.assoc_opt "Copilot-Vision-Request" headers = Some "true"
     && List.assoc_opt "X-GitHub-Api-Version" headers = Some "2026-08-01");
  check "copilot interaction"
    (P.Copilot.interaction_type ~kind:"title" ~is_child:false
     = "conversation-background");
  (* azure *)
  check "azure resource valid" (P.Azure.valid_resource_name "my-resource1");
  check "azure resource invalid" (not (P.Azure.valid_resource_name "-bad_name"));
  check "azure resource url"
    (P.Azure.resource_url "r" = "https://r.openai.azure.com/openai");
  (* cloudflare *)
  check "workers endpoint"
    (P.Cloudflare.workers_endpoint "acc"
     = "https://api.cloudflare.com/client/v4/accounts/acc/ai/v1");
  check "workers form hidden with account"
    (P.Cloudflare.workers_form ~configured_base_url:None ~account_id:(Some "a") = []);
  check "gateway form both"
    (List.length
       (P.Cloudflare.gateway_form ~configured_base_url:None ~account_id:None
          ~gateway_id:None)
     = 2);
  check "gateway form none with baseURL"
    (P.Cloudflare.gateway_form ~configured_base_url:(Some "https://x")
       ~account_id:None ~gateway_id:None
     = []);
  (* openrouter *)
  check "openrouter referer"
    (List.assoc_opt "HTTP-Referer" P.Openrouter.referer_headers
     = Some "https://opencode.ai/");
  check "openrouter base default"
    (P.Openrouter.resolve_base_url None = Some "https://openrouter.ai/api/v1");
  check "openrouter base invalid" (P.Openrouter.resolve_base_url (Some "ftp://x") = None);
  let models =
    P.Openrouter.decode_user_models
      (Json.parse_exn {|{"data":[{"id":"a/b"},{"bad":1},{"id":"c"}]}|})
  in
  check "openrouter tolerant decode" (models = [ "a/b"; "c" ]);
  check "openrouter filter"
    (P.Openrouter.filter_allowed ~allowed:models [ "a/b"; "x"; "c" ] = [ "a/b"; "c" ]);
  (* poe *)
  let param pairs key = List.assoc_opt key pairs in
  check "poe callback state"
    (P.Poe.callback_error ~state:"s" ~param:(param [ ("state", "x") ])
     = Some "Invalid OAuth state");
  check "poe callback issuer optional"
    (P.Poe.callback_error ~state:"s"
       ~param:(param [ ("state", "s"); ("code", "c") ])
     = None);
  check "poe callback error hides state"
    (P.Poe.callback_error ~state:"secret"
       ~param:(param [ ("state", "secret"); ("error", "denied secret") ])
     = Some "Poe authorization failed");
  check "poe cancelled"
    (P.Poe.cancelled ~state:"s"
       ~param:(param [ ("state", "s"); ("error", "access_denied") ]));
  check "poe expiry cap"
    (P.Poe.expires ~now_ms:0 None = Ok P.Poe.max_expiry);
  (* databricks *)
  check "databricks host strip"
    (P.Databricks.normalize_host "https://dbc.example.com///" = "dbc.example.com");
  check "databricks substitute"
    (P.Databricks.substitute_host
       ~base_url:"https://${DATABRICKS_HOST}/serving" ~host:"h"
     = "https://h/serving");
  check "databricks claude cache"
    (P.Databricks.cache_format "databricks-claude-sonnet" = Some "anthropic");
  (* local discovery *)
  let ollama =
    P.Ollama.decode
      ~tags:
        (Json.parse_exn
           {|{"models":[{"name":"llama","model":"llama:latest","details":{"family":"llama"}},{"name":"embed","model":"embed:latest","details":{"family":"bert"}}]}|})
      ~show:(fun model ->
        if model = "llama:latest" then
          Some
            (Json.parse_exn
               {|{"capabilities":["completion","tools"],"model_info":{"llama.context_length":8192}}|})
        else
          Some (Json.parse_exn {|{"capabilities":["embedding"]}|}))
  in
  check "ollama completion only" (List.length ollama = 1);
  check "ollama tools/context"
    ((List.hd ollama).tools && (List.hd ollama).context = Some 8192);
  let lm =
    P.Lmstudio.decode
      (Json.parse_exn
         {|{"models":[{"type":"llm","key":"qwen","display_name":"Qwen","architecture":"qwen3","loaded_instances":[{"config":{"context_length":4096}},{"config":{"context_length":8192}}],"max_context_length":32768,"capabilities":{"vision":true,"trained_for_tool_use":true}},{"type":"embedding","key":"e","display_name":"E","loaded_instances":[],"max_context_length":512}]}|})
  in
  check "lmstudio llm only" (List.length lm = 1);
  check "lmstudio min loaded context" ((List.hd lm).context = Some 4096);
  check "lmstudio vision/tools" ((List.hd lm).vision && (List.hd lm).tools);
  let vllm =
    P.Vllm.decode
      (Json.parse_exn
         {|{"data":[{"id":"m1","owned_by":"vllm","max_model_len":16384},{"id":"m2","owned_by":"other","max_model_len":1}]}|})
  in
  check "vllm owned filter" (List.length vllm = 1 && (List.hd vllm).context = Some 16384);
  check "local root strip"
    (P.Local.root_of ~suffixes:P.Ollama.strip_suffixes "http://127.0.0.1:11434/v1/"
     = "http://127.0.0.1:11434");
  (* gateways *)
  check "portkey non-chat"
    (not (P.Gateway_plugin.is_chat_model P.Gateway_plugin.portkey "text-embedding-3"));
  check "bifrost non-chat"
    (not (P.Gateway_plugin.is_chat_model P.Gateway_plugin.bifrost "whisper-1"));
  check "litellm chat mode" (P.Gateway_plugin.litellm_chat_mode "responses");
  check "modal cache key"
    (P.Modal.models_cache_key ~connection_key:None ~fingerprint:"fp"
       ~base_url:"https://m.example.com/"
     = "modal:env:MODAL_PROXY_TOKEN:fp:https://m.example.com");
  (* gitlab/snowflake/xai/chatgpt constants *)
  check "gitlab client override"
    (P.Gitlab.client_id ~env_override:(Some " custom ") = "custom");
  check "snowflake base"
    (P.Snowflake.base_url "acct"
     = "https://acct.snowflakecomputing.com/api/v2/cortex/v1");
  check "xai scope" (P.contains_ci "grok-cli:access" P.Xai.scope);
  check "chatgpt token url"
    (P.Chatgpt.token_url = "https://auth.openai.com/api/accounts/oauth/token");
  print_endline "test_provider_plugins ok"
