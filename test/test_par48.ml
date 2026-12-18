open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("check failed: " ^ name)
let json s = match Json.parse s with Ok j -> j | Error _ -> failwith "json"

let () =
  (* Copilot decode/filter/derive/auto *)
  let models =
    Subscription_models.Copilot.decode_models
      (json
         {|{"data":[
           {"model_picker_enabled":true,"id":"claude-x","name":"Claude X","version":"claude-x-2026-01-01","supported_endpoints":["/v1/messages"],"billing":{"auto_discount":0.5,"token_prices":{"batch_size":1000000,"default":{"input_price":3,"output_price":15,"cache_read_price":0.3}}},"capabilities":{"family":"claude","limits":{"max_context_window_tokens":200000,"max_output_tokens":64000,"max_prompt_tokens":150000,"vision":{"max_prompt_image_size":1,"max_prompt_images":1,"supported_media_types":["image/png","application/pdf"]}},"supports":{"tool_calls":true,"vision":true,"reasoning_effort":["low","high"],"adaptive_thinking":true}}},
           {"model_picker_enabled":false,"id":"gpt-5-mini","name":"GPT5 mini","version":"1","capabilities":{"family":"gpt","limits":{"max_output_tokens":1000,"max_prompt_tokens":900},"supports":{"tool_calls":false}}},
           {"model_picker_enabled":true,"id":"bad","name":"Bad","version":"1","policy":{"state":"disabled"},"capabilities":{"family":"x","limits":{"max_output_tokens":1,"max_prompt_tokens":1},"supports":{"tool_calls":true}}},
           {"id":"incomplete"}
         ]}|})
  in
  check "copilot filter" (List.length models = 2);
  let existing =
    [ Models_catalog.empty_model "github-copilot" "alias-x" ]
    |> List.map (fun m -> { m with Models_catalog.model_id = "claude-x"; name = "Alias" })
  in
  let derived =
    Subscription_models.Copilot.derive ~root:"https://api.githubcopilot.com"
      models existing [ "balance" ]
  in
  check "copilot derive count" (List.length derived = 4);
  let claude = List.hd derived in
  check "copilot alias name" (claude.name = "Alias");
  check "copilot pdf" (List.mem "pdf" claude.capabilities.input);
  check "copilot cost" ((List.hd claude.cost).input = 0.03);
  check "copilot variants" (List.length claude.variants = 2);
  let auto = List.nth derived 3 in
  check "copilot auto" (auto.id = "auto" && auto.limit_output = 64000);
  let tiers =
    Subscription_models.Copilot.decode_tiers
      (json {|{"auto":{"tiers":[{"id":"balance","type":"auto","status":{"enabled":true}},{"id":"off","type":"auto","status":{"enabled":false}},{"bad":1}]}}|})
  in
  check "copilot tiers" (tiers = [ "balance" ]);
  (* DO routers sorted *)
  let routers =
    Subscription_models.digitalocean_models
      (json {|{"model_routers":[{"name":"zeta"},{"name":"alpha"}]}|})
  in
  check "do routers"
    (List.map (fun (m : Models_catalog.model_info) -> m.id) routers
     = [ "router:alpha"; "router:zeta" ]);
  (* LiteLLM group: smallest limits, all-capabilities, mode filter *)
  let discovered =
    Subscription_models.Litellm.decode_info
      (json
         {|{"data":[
           {"model_name":"claude-a","litellm_params":{"model":"anthropic/claude-a"},"model_info":{"mode":"chat","max_input_tokens":200000,"max_output_tokens":8000,"supports_function_calling":true,"supports_vision":true,"supports_reasoning":true,"input_cost_per_token":0.000003,"output_cost_per_token":0.000015}},
           {"model_name":"claude-a","model_info":{"mode":"chat","max_input_tokens":100000,"max_output_tokens":4000,"supports_function_calling":true,"supports_vision":false,"supports_reasoning":true}},
           {"model_name":"embed","model_info":{"mode":"embedding"}}
         ]}|})
  in
  check "litellm group" (List.length discovered = 1);
  let item = List.hd discovered in
  check "litellm limits" (item.context = Some 100000 && item.output = Some 4000);
  check "litellm caps" (item.tools && not item.vision && item.claude);
  let listed =
    Subscription_models.Litellm.decode_listed
      (json {|{"data":[{"id":"m1","mode":"responses","max_input_tokens":10}]}|})
  in
  check "litellm listed" (List.length listed = 1 && (List.hd listed).listed);
  (* Google plan snapshot *)
  let google =
    {
      Models_catalog.provider = Models_catalog.empty_provider "google";
      models =
        [
          Models_catalog.empty_model "google" "gemini-4-hydrogen";
          Models_catalog.empty_model "google" "other";
        ];
      environment = [];
    }
  in
  let plan = Subscription_models.google_plan_snapshot google in
  check "google plan"
    (List.length plan.models = 1
    && (List.hd plan.models).name = "Gemini 4 Hydrogen"
    && (List.hd plan.models).cost = []);
  (* GitLab transform *)
  let gitlab =
    Subscription_models.gitlab_apply []
      [ { Subscription_models.id = "duo-workflow-x"; name = "X"; ref = "r1"; context = 100; output = 10 } ]
  in
  check "gitlab"
    ((List.hd gitlab).name = "Agent Platform (X)"
    && List.mem "pdf" (List.hd gitlab).capabilities.input);
  print_endline "test_par48 ok"
