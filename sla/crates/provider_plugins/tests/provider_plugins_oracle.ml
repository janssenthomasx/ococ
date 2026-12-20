(* Differential oracle for lib/provider_plugins.ml. Mirrors
   provider_plugins_harness.sla line for line. Models_catalog
   is the tests/models_catalog_stub.ml extraction. *)

open Provider_plugins

let lab label value = Printf.printf "%s%s\n" label value; flush stdout
let bool_str = string_of_bool
let opt_str = function Some v -> v | None -> "-"
let opt_int = function Some v -> string_of_int v | None -> "-"
let join_strs items = "[" ^ String.concat "," items ^ "]"

let render_pairs pairs =
  "["
  ^ String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)
  ^ "]"

let hj text =
  match Json.parse text with
  | Ok value -> value
  | Error _ -> Json.String "PARSE-FAIL"

let render_model (m : local_model) =
  String.concat "|"
    [ m.id; m.name; opt_str m.family; bool_str m.tools;
      bool_str m.vision; opt_int m.context; bool_str m.decision ]

let render_models models =
  "[" ^ String.concat ";" (List.map render_model models) ^ "]"

let render_form form =
  "["
  ^ String.concat ";"
      (List.map
         (fun (f : form_field) ->
           String.concat "|"
             [ f.key; f.title; opt_str f.placeholder;
               bool_str f.required ])
         form)
  ^ "]"

let () =
  lab "gateway1 " (opt_str (gateway_url " https://api.example.com/v1/ " "/v1"));
  lab "gateway2 " (opt_str (gateway_url "https://api.example.com/v1?x=1#frag" ""));
  lab "gateway3 " (opt_str (gateway_url "ftp://api.example.com" ""));
  lab "gateway4 " (opt_str (gateway_url "https://" ""));
  lab "gateway5 " (opt_str (gateway_url "http://host///" "/v1"));
  lab "gateway6 " (opt_str (gateway_url "https://h/v1/v1" "/v1"));
  lab "aliases " (render_pairs catalog_aliases);
  lab "makers " (join_strs catalog_makers);
  lab "ua " (user_agent ~channel:"stable" ~version:"1.2.3" ~name:"cli");
  lab "contains " (bool_str (contains_ci "CLAUDE" "x-claude-y"));
  lab "contains-empty " (bool_str (contains_ci "" "abc"));
  lab "contains-no " (bool_str (contains_ci "abcd" "abc"))

let render_search label self id =
  let catalogs, candidates = catalog_search ~self id in
  lab label (join_strs catalogs ^ " " ^ join_strs candidates)

let () =
  render_search "search1 " "litellm" "bedrock/claude-x";
  render_search "search2 " "openai" "gpt-5";
  render_search "search3 " "portkey" "@slug/model-x";
  render_search "search4 " "kong" "gemini/gemini-2";
  render_search "search5 " "google" "vertex/model";
  render_search "search6 " "bifrost" "/leading";
  render_search "search7 " "anthropic" "anthropic/claude";
  render_search "search8 " "x" "unknown/model"

let () =
  lab "copilot-consts "
    (String.concat " "
       [ Copilot.client_id; Copilot.api_version;
         Copilot.user_api_version;
         string_of_int Copilot.polling_safety_margin_ms ]);
  lab "copilot-utility " (join_strs Copilot.utility_title_models);
  lab "copilot-domain1 " (Copilot.normalize_domain "https://ghe.example.com/");
  lab "copilot-domain2 " (Copilot.normalize_domain "http://ghe.example.com//");
  lab "copilot-domain3 " (Copilot.normalize_domain "ghe.example.com");
  lab "copilot-device " (Copilot.device_url "github.com");
  lab "copilot-token " (Copilot.token_url "github.com");
  lab "copilot-user-none " (Copilot.user_url None);
  lab "copilot-user-ent " (Copilot.user_url (Some "https://ghe.example.com/"));
  lab "copilot-base-none " (Copilot.base_url None);
  lab "copilot-base-ent " (Copilot.base_url (Some "ghe.example.com"));
  lab "copilot-meta1 "
    (Copilot.base_url_of_metadata
       ~api_endpoint:(Some " https://api.example.com/// ")
       ~enterprise_url:None);
  lab "copilot-meta2 "
    (Copilot.base_url_of_metadata ~api_endpoint:(Some "  ")
       ~enterprise_url:(Some "ghe.example.com"));
  lab "copilot-meta3 "
    (Copilot.base_url_of_metadata ~api_endpoint:None ~enterprise_url:None)

let () =
  lab "entitle1 "
    (opt_str (Copilot.entitlement_error ~chat_enabled:true
                ~can_signup_for_limited:false));
  lab "entitle2 "
    (opt_str (Copilot.entitlement_error ~chat_enabled:false
                ~can_signup_for_limited:true));
  lab "entitle3 "
    (opt_str (Copilot.entitlement_error ~chat_enabled:false
                ~can_signup_for_limited:false));
  lab "interact1 " (Copilot.interaction_type ~kind:"compaction" ~is_child:true);
  lab "interact2 " (Copilot.interaction_type ~kind:"title" ~is_child:false);
  lab "interact3 " (Copilot.interaction_type ~kind:"chat" ~is_child:true);
  lab "interact4 " (Copilot.interaction_type ~kind:"chat" ~is_child:false);
  lab "copilot-headers1 "
    (render_pairs
       (Copilot.request_headers ~token:"tok" ~user_agent:"ua" ~agent:true
          ~vision:true ~existing_initiator:false));
  lab "copilot-headers2 "
    (render_pairs
       (Copilot.request_headers ~token:"tok" ~user_agent:"ua" ~agent:false
          ~vision:false ~existing_initiator:true));
  lab "copilot-headers3 "
    (render_pairs
       (Copilot.request_headers ~token:"tok" ~user_agent:"ua" ~agent:false
          ~vision:false ~existing_initiator:false))

let () =
  lab "azure-consts "
    (String.concat " "
       [ Azure.cognitive_scope; Azure.foundry_scope;
         Azure.management_scope; Azure.management_url ]);
  lab "azure-resource " (Azure.resource_url "my-res");
  lab "azure-valid1 " (bool_str (Azure.valid_resource_name "a-1"));
  lab "azure-valid2 " (bool_str (Azure.valid_resource_name "-a"));
  lab "azure-valid3 " (bool_str (Azure.valid_resource_name ""));
  lab "azure-valid4 " (bool_str (Azure.valid_resource_name "a_b"));
  lab "azure-cmd " (join_strs (Azure.token_command Azure.cognitive_scope));
  lab "cf-account " (render_form [ Cloudflare.account_field ]);
  lab "cf-gateway " (render_form [ Cloudflare.gateway_field ]);
  lab "cf-endpoint " (Cloudflare.workers_endpoint "acc1");
  lab "cf-workers1 "
    (render_form
       (Cloudflare.workers_form ~configured_base_url:None ~account_id:None));
  lab "cf-workers2 "
    (render_form
       (Cloudflare.workers_form ~configured_base_url:(Some "u")
          ~account_id:None));
  lab "cf-workers3 "
    (render_form
       (Cloudflare.workers_form ~configured_base_url:None
          ~account_id:(Some "a")));
  lab "cf-gwform1 "
    (render_form
       (Cloudflare.gateway_form ~configured_base_url:None ~account_id:None
          ~gateway_id:None));
  lab "cf-gwform2 "
    (render_form
       (Cloudflare.gateway_form ~configured_base_url:None
          ~account_id:(Some "a") ~gateway_id:None));
  lab "cf-gwform3 "
    (render_form
       (Cloudflare.gateway_form ~configured_base_url:(Some "u")
          ~account_id:None ~gateway_id:None));
  lab "cf-gwform4 "
    (render_form
       (Cloudflare.gateway_form ~configured_base_url:None
          ~account_id:(Some "a") ~gateway_id:(Some "g")))

let () =
  lab "or-consts " (Openrouter.package ^ " " ^ Openrouter.default_base_url);
  lab "or-referer " (render_pairs Openrouter.referer_headers);
  lab "or-base1 " (opt_str (Openrouter.resolve_base_url None));
  lab "or-base2 " (opt_str (Openrouter.resolve_base_url (Some "  ")));
  lab "or-base3 "
    (opt_str (Openrouter.resolve_base_url (Some "https://gw.example.com/api/?k=1")));
  lab "or-base4 " (opt_str (Openrouter.resolve_base_url (Some "not-a-url")));
  lab "or-models-url "
    (Openrouter.user_models_url "https://openrouter.ai/api/v1");
  lab "or-decode1 "
    (join_strs
       (Openrouter.decode_user_models
          (hj "{\"data\":[{\"id\":\"a\"},{\"id\":\"\"},{\"x\":1},{\"id\":2},{\"id\":\"b\"}]}")));
  lab "or-decode2 "
    (join_strs (Openrouter.decode_user_models (hj "{\"data\":{}}")));
  lab "or-decode3 " (join_strs (Openrouter.decode_user_models (hj "[]")));
  lab "or-filter "
    (join_strs
       (Openrouter.filter_allowed ~allowed:[ "a"; "c" ] [ "a"; "b"; "c" ]))

let () =
  lab "xai-consts "
    (String.concat " "
       [ Xai.client_id; Xai.issuer; Xai.device_grant; Xai.scope;
         string_of_int Xai.polling_safety_margin_ms ]);
  lab "xai-pos1 " (string_of_int (Xai.positive_seconds 5 9));
  lab "xai-pos2 " (string_of_int (Xai.positive_seconds 0 9));
  lab "xai-pos3 " (string_of_int (Xai.positive_seconds (-3) 9));
  lab "chatgpt1 "
    (String.concat " "
       [ Chatgpt.registration_client_id; Chatgpt.agent_name; Chatgpt.issuer ]);
  lab "chatgpt2 " (Chatgpt.token_url ^ " " ^ Chatgpt.revoke_url);
  lab "chatgpt3 "
    (String.concat " "
       [ Chatgpt.resource; Chatgpt.token_sharing_scope;
         Chatgpt.host_id_storage_key; Chatgpt.expired_storage_key ])

let () =
  lab "gitlab-consts "
    (String.concat " "
       [ Gitlab.bundled_client_id; Gitlab.legacy_client_id;
         Gitlab.gitlab_com_host; Gitlab.oauth_scope; Gitlab.redirect_uri;
         string_of_int Gitlab.discovery_timeout_s ]);
  lab "gitlab-instance1 " (Gitlab.instance_url ~env:None);
  lab "gitlab-instance2 "
    (Gitlab.instance_url ~env:(Some "https://gl.example.com"));
  lab "gitlab-client1 " (Gitlab.client_id ~env_override:None);
  lab "gitlab-client2 " (Gitlab.client_id ~env_override:(Some "  custom-id "));
  lab "gitlab-client3 " (Gitlab.client_id ~env_override:(Some "   "));
  lab "snow-consts " Snowflake.client_id;
  lab "snow-account1 " (opt_str (Snowflake.normalize_account (Some "  acct ")));
  lab "snow-account2 " (opt_str (Snowflake.normalize_account (Some " ")));
  lab "snow-account3 " (opt_str (Snowflake.normalize_account None));
  lab "snow-issuer " (Snowflake.issuer "acct");
  lab "snow-base " (Snowflake.base_url "acct");
  lab "snow-token1 "
    (opt_str (Snowflake.env_token ~token:(Some "t") ~pat:(Some "p")));
  lab "snow-token2 "
    (opt_str (Snowflake.env_token ~token:None ~pat:(Some "p")));
  lab "snow-token3 "
    (opt_str (Snowflake.env_token ~token:(Some "") ~pat:(Some "p")));
  lab "snow-token4 " (opt_str (Snowflake.env_token ~token:None ~pat:None))

let param_of pairs name = List.assoc_opt name pairs

let () =
  lab "poe-consts "
    (String.concat " "
       [ Poe.client_id; Poe.issuer; Poe.token_url; Poe.scope;
         string_of_int Poe.max_expiry; Poe.refresh_error ]);
  lab "poe-auth-url "
    (Poe.authorize_url ~redirect_uri:"http://127.0.0.1/cb" ~challenge:"chal"
       ~state:"st");
  lab "poe-cb1 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:(param_of [ ("state", "xx"); ("code", "c1") ])));
  lab "poe-cb2 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:(param_of [ ("code", "c1"); ("iss", "https://poe.com") ])));
  lab "poe-cb3 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:
            (param_of [ ("state", "st"); ("iss", "https://evil.example") ])));
  lab "poe-cb4 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:(param_of [ ("state", "st"); ("error", "access_denied") ])));
  lab "poe-cb5 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:
            (param_of
               [ ("state", "st"); ("error", "server_error");
                 ("error_description", "boom happened") ])));
  lab "poe-cb6 "
    (opt_str
       (Poe.callback_error ~state:"secret-state"
          ~param:
            (param_of
               [ ("state", "secret-state"); ("error", "server_error");
                 ("error_description", "echo SECRET-STATE here") ])));
  lab "poe-cb7 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:(param_of [ ("state", "st"); ("code", "  c1 ") ])));
  lab "poe-cb8 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:(param_of [ ("state", "st"); ("code", "  ") ])));
  lab "poe-cb9 "
    (opt_str
       (Poe.callback_error ~state:"st"
          ~param:(param_of [ ("state", "st") ])))

let render_expires = function
  | Ok value -> "ok:" ^ string_of_int value
  | Error message -> "err:" ^ message

let () =
  lab "poe-cancel1 "
    (bool_str
       (Poe.cancelled ~state:"st"
          ~param:(param_of [ ("state", "st"); ("error", "access_denied") ])));
  lab "poe-cancel2 "
    (bool_str
       (Poe.cancelled ~state:"st"
          ~param:
            (param_of
               [ ("state", "st"); ("iss", "https://evil.example");
                 ("error", "access_denied") ])));
  lab "poe-cancel3 "
    (bool_str
       (Poe.cancelled ~state:"st"
          ~param:(param_of [ ("state", "st"); ("error", "other") ])));
  lab "poe-cancel4 "
    (bool_str
       (Poe.cancelled ~state:"st"
          ~param:(param_of [ ("state", "xx"); ("error", "access_denied") ])));
  lab "poe-exp1 " (render_expires (Poe.expires ~now_ms:1000 None));
  lab "poe-exp2 " (render_expires (Poe.expires ~now_ms:1000 (Some 60)));
  lab "poe-exp3 "
    (render_expires (Poe.expires ~now_ms:8_640_000_000_000_000 (Some 1)));
  lab "poe-exp4 " (render_expires (Poe.expires ~now_ms:0 (Some (-5))))

let () =
  lab "db-host1 " (Databricks.normalize_host " https://ws.example.com/// ");
  lab "db-host2 " (Databricks.normalize_host "http://ws.example.com/");
  lab "db-host3 " (Databricks.normalize_host "ws.example.com");
  lab "db-sub1 "
    (Databricks.substitute_host
       ~base_url:"https://${DATABRICKS_HOST}/api/${DATABRICKS_HOST}"
       ~host:"https://ws.example.com/");
  lab "db-sub2 "
    (Databricks.substitute_host ~base_url:"https://fixed.example.com/api"
       ~host:"ws.example.com");
  lab "db-sub3 "
    (Databricks.substitute_host ~base_url:"https://${databricks_host}/api"
       ~host:"ws.example.com");
  lab "db-cache1 " (opt_str (Databricks.cache_format "databricks-claude-sonnet"));
  lab "db-cache2 " (opt_str (Databricks.cache_format "gpt-5"));
  lab "sap-env " (join_strs Sap.env_names);
  lab "sap-error " (Sap.factory_error "@sap/pkg");
  lab "local-consts "
    (String.concat " "
       [ string_of_int Local.request_timeout_s;
         string_of_int Local.discovery_interval_s; Local.package;
         Local.decision_package ]);
  lab "local-root1 "
    (Local.root_of ~suffixes:Ollama.strip_suffixes
       " http://127.0.0.1:11434/v1/ ");
  lab "local-root2 "
    (Local.root_of ~suffixes:Ollama.strip_suffixes "http://h/api");
  lab "local-root3 "
    (Local.root_of ~suffixes:Lmstudio.strip_suffixes "http://h/api/v1");
  lab "local-root4 "
    (Local.root_of ~suffixes:Lmstudio.strip_suffixes "http://h/v1/api/v1");
  lab "local-root5 " (Local.root_of ~suffixes:[] "http://h/v1")

let () =
  let tags =
    hj
      "{\"models\":[{\"model\":\"b-model\",\"name\":\"B\",\"details\":{\"family\":\"fam-b\"}},{\"model\":\"a-model\"},{\"model\":\"\"},{\"name\":\"no-model\"},{\"model\":\"c-model\",\"name\":\"C\"},{\"model\":\"d-model\"}]}"
  in
  let show = function
    | "a-model" ->
        Some
          (hj
             "{\"capabilities\":[\"completion\",\"tools\"],\"details\":{\"family\":\"fam-a\"},\"model_info\":{\"llama.context_length\":8192,\"other\":1}}")
    | "b-model" ->
        Some
          (hj
             "{\"capabilities\":[\"completion\",\"vision\",7],\"model_info\":{\"x.context_length\":0,\"y.context_length\":4096.0}}")
    | "c-model" -> Some (hj "{\"capabilities\":[\"embedding\"]}")
    | _ -> None
  in
  lab "ollama-decode " (render_models (Ollama.decode ~tags ~show));
  lab "ollama-empty "
    (render_models (Ollama.decode ~tags:(hj "{}") ~show:(fun _ -> None)));
  lab "ollama-notarray "
    (render_models
       (Ollama.decode ~tags:(hj "{\"models\":{}}") ~show:(fun _ -> None)));
  lab "ollama-consts "
    (Ollama.origin ^ " " ^ join_strs Ollama.strip_suffixes)

let () =
  let json =
    hj
      "{\"models\":[{\"type\":\"llm\",\"key\":\"z-model\",\"display_name\":\"Zed\",\"architecture\":\"llama\",\"capabilities\":{\"trained_for_tool_use\":true,\"vision\":false},\"loaded_instances\":[{\"config\":{\"context_length\":4096}},{\"config\":{\"context_length\":2048}},{\"config\":{}}],\"max_context_length\":8192},{\"type\":\"decision\",\"key\":\"a-dec\",\"display_name\":\"\",\"has_vision_adapter\":true,\"max_context_length\":1024.5},{\"type\":\"embedding\",\"key\":\"e-model\"},{\"type\":\"llm\",\"key\":\"\"},{\"type\":\"llm\"}]}"
  in
  lab "lm-decode " (render_models (Lmstudio.decode json));
  lab "lm-empty " (render_models (Lmstudio.decode (hj "{\"models\":null}")));
  lab "lm-consts "
    (Lmstudio.origin ^ " " ^ join_strs Lmstudio.strip_suffixes);
  let vjson =
    hj
      "{\"data\":[{\"id\":\"m2\",\"owned_by\":\"vllm\",\"max_model_len\":32768},{\"id\":\"m1\",\"owned_by\":\"vllm\"},{\"id\":\"x\",\"owned_by\":\"other\"},{\"id\":\"\",\"owned_by\":\"vllm\"},{\"id\":\"m3\",\"owned_by\":\"vllm\",\"max_model_len\":1e3}]}"
  in
  lab "vllm-decode " (render_models (Vllm.decode vjson));
  lab "vllm-empty " (render_models (Vllm.decode (hj "{}")));
  lab "vllm-origin " Vllm.origin

let render_spec (spec : Gateway_plugin.spec) =
  String.concat "|"
    [ spec.provider_id; join_strs spec.key_env;
      join_strs spec.base_url_env; opt_str spec.key_header;
      opt_str spec.default_root; join_strs spec.non_chat_markers;
      opt_int spec.max_pages ]

let () =
  lab "spec-litellm " (render_spec Gateway_plugin.litellm);
  lab "spec-portkey " (render_spec Gateway_plugin.portkey);
  lab "spec-kong " (render_spec Gateway_plugin.kong);
  lab "spec-bifrost " (render_spec Gateway_plugin.bifrost);
  lab "chat1 "
    (bool_str (Gateway_plugin.is_chat_model Gateway_plugin.portkey "gpt-5"));
  lab "chat2 "
    (bool_str
       (Gateway_plugin.is_chat_model Gateway_plugin.portkey "text-EMBED-3"));
  lab "chat3 "
    (bool_str
       (Gateway_plugin.is_chat_model Gateway_plugin.bifrost "whisper-1"));
  lab "chat4 "
    (bool_str
       (Gateway_plugin.is_chat_model Gateway_plugin.litellm "embed-x"));
  lab "litellm-mode1 " (bool_str (Gateway_plugin.litellm_chat_mode "chat"));
  lab "litellm-mode2 "
    (bool_str (Gateway_plugin.litellm_chat_mode "responses"));
  lab "litellm-mode3 "
    (bool_str (Gateway_plugin.litellm_chat_mode "embedding"));
  lab "modal-env " Modal.env_name;
  lab "modal-key1 "
    (Modal.models_cache_key ~connection_key:None ~fingerprint:"fp1"
       ~base_url:"https://modal.example.com///");
  lab "modal-key2 "
    (Modal.models_cache_key ~connection_key:(Some "conn")
       ~fingerprint:"fp2" ~base_url:"https://m.example.com");
  lab "claude-agent "
    (String.concat " "
       [ Claude_agent.provider_id; Claude_agent.integration_name;
         Claude_agent.setup_url ])

let render_rule (rule : Attribution.rule) =
  String.concat "|"
    [ rule.id; rule.package; opt_str rule.base_url;
      render_pairs rule.headers;
      (match rule.user_wins with
       | Attribution.All -> "all"
       | Attribution.Keys keys -> "keys" ^ join_strs keys);
      bool_str rule.configured_only; bool_str rule.active_only ]

let () =
  List.iter (fun rule -> lab "rule " (render_rule rule)) Attribution.rules;
  lab "attr-referer " (render_pairs Attribution.referer);
  lab "attr-compat " Attribution.openai_compatible

let provider id activation package settings headers : Models_catalog.provider_info =
  { id; canonical = None; integration_id = None; name = id; activation;
    package; settings; headers; body = None; identity = None }

let kilo_provider headers =
  provider "kilo" Models_catalog.Auto
    "@opencode/ai/providers/openai-compatible"
    (Some (hj "{\"baseURL\":\"https://api.kilo.ai/api/gateway\"}"))
    headers

let () =
  lab "match-kilo "
    (bool_str (Attribution.matches Attribution.kilo (kilo_provider None)));
  lab "match-kilo-configured-in "
    (bool_str
       (Attribution.matches ~configured:[ "kilo" ] Attribution.kilo
          (kilo_provider None)));
  lab "match-kilo-configured-out "
    (bool_str
       (Attribution.matches ~configured:[ "other" ] Attribution.kilo
          (kilo_provider None)));
  let wrong_url =
    provider "kilo" Models_catalog.Auto
      "@opencode/ai/providers/openai-compatible"
      (Some (hj "{\"baseURL\":\"https://elsewhere.example\"}"))
      None
  in
  lab "match-wrong-url "
    (bool_str (Attribution.matches Attribution.kilo wrong_url));
  let no_settings =
    provider "kilo" Models_catalog.Auto
      "@opencode/ai/providers/openai-compatible" None None
  in
  lab "match-no-settings "
    (bool_str (Attribution.matches Attribution.kilo no_settings));
  let cerebras =
    provider "cerebras" Models_catalog.Disabled
      "@opencode/ai/providers/cerebras" None None
  in
  lab "match-cerebras "
    (bool_str (Attribution.matches Attribution.cerebras cerebras));
  let llm_disabled =
    provider "llmgateway" Models_catalog.Disabled
      "@opencode/ai/providers/openai-compatible"
      (Some (hj "{\"baseURL\":\"https://api.llmgateway.io/v1\"}"))
      None
  in
  lab "match-llm-disabled "
    (bool_str (Attribution.matches Attribution.llmgateway llm_disabled));
  let llm_enabled =
    provider "llmgateway" Models_catalog.Enabled
      "@opencode/ai/providers/openai-compatible"
      (Some (hj "{\"baseURL\":\"https://api.llmgateway.io/v1\"}"))
      None
  in
  lab "match-llm-enabled "
    (bool_str (Attribution.matches Attribution.llmgateway llm_enabled));
  lab "base-url-of " (opt_str (Attribution.base_url_of (kilo_provider None)));
  lab "base-url-of-none " (opt_str (Attribution.base_url_of no_settings))

let () =
  lab "stamp-none "
    (render_pairs (Attribution.stamp Attribution.kilo None));
  lab "stamp-existing "
    (render_pairs
       (Attribution.stamp Attribution.kilo
          (Some [ ("X-Title", "mine"); ("X-Extra", "keep") ])));
  lab "stamp-userwins-all "
    (render_pairs
       (Attribution.stamp Attribution.zenmux
          (Some [ ("X-Title", "mine"); ("X-Extra", "keep") ])));
  lab "stamp-nvidia "
    (render_pairs
       (Attribution.stamp Attribution.nvidia
          (Some
             [ ("X-BILLING-INVOKE-ORIGIN", "mine");
               ("HTTP-Referer", "mine-ref") ])));
  lab "stamp-dup "
    (render_pairs
       (Attribution.stamp Attribution.cerebras
          (Some
             [ ("X-Cerebras-3rd-Party-Integration", "old");
               ("X-Cerebras-3rd-Party-Integration", "older") ])))

let render_provider (p : Models_catalog.provider_info) =
  p.id ^ "|"
  ^ (match p.headers with
     | Some headers -> render_pairs headers
     | None -> "-")

let apply_providers () =
  [ kilo_provider (Some [ ("X-Title", "mine") ]);
    provider "other" Models_catalog.Auto
      "@opencode/ai/providers/openai-compatible"
      (Some (hj "{\"baseURL\":\"https://elsewhere.example\"}"))
      None ]

let () =
  List.iter
    (fun p -> lab "apply " (render_provider p))
    (Attribution.apply Attribution.kilo (apply_providers ()));
  List.iter
    (fun p -> lab "apply-configured " (render_provider p))
    (Attribution.apply ~configured:[ "other" ] Attribution.kilo
       (apply_providers ()))

let kind_str = function
  | Env -> "env"
  | Key -> "key"
  | Oauth -> "oauth"
  | External -> "external"

let render_method (m : auth_method) =
  String.concat ":"
    [ kind_str m.kind; opt_str m.method_id; opt_str m.label;
      join_strs m.env_names; render_form m.form ]

let render_plugin (p : plugin) =
  String.concat "|"
    ([ p.plugin_id; p.provider_id; p.integration_id;
       opt_str p.discovery_path; opt_str p.default_base_url;
       opt_str p.key_header ]
     @ [ String.concat ";" (List.map render_method p.methods) ])

let () =
  lab "registry-count " (string_of_int (List.length all));
  List.iter (fun p -> lab "plugin " (render_plugin p)) all

let () =
  lab "find-openai "
    (match find "openai" with Some p -> p.plugin_id | None -> "-");
  lab "find-nope "
    (match find "nope" with Some p -> p.plugin_id | None -> "-");
  lab "env-azure " (join_strs (env_names "azure"));
  lab "env-snowflake " (join_strs (env_names "snowflake-cortex"));
  lab "env-ollama " (join_strs (env_names "ollama"));
  lab "env-nope " (join_strs (env_names "nope"));
  lab "env-litellm " (join_strs (env_names "litellm"))
