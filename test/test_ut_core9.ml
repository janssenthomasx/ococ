open Ocaml_opencode_lib

(* Ported unit tests, next core batch: variant.test.ts (full),
   config/model.test.ts, state-group.test.ts (full), form.test.ts.
   Effect-harness wiring (layers, scopes, bus publication) is
   expressed with explicit values; the decisions those tests assert
   are ported case for case. The two form bus-publication-failure
   cases have no counterpart in the synchronous form store and are
   noted at the form section. *)

let json text = Json.parse_exn text

let check_json label actual expected =
  if not (Json.equal actual (json expected)) then begin
    Printf.eprintf "%s\n  actual:   %s\n  expected: %s\n" label
      (Json.to_string actual) expected;
    assert false
  end

(* ---------- variant.test.ts ---------- *)

let model ?output ?(provider_id = "test") package id : Variant.model =
  {
    provider_id;
    id;
    model_id = Some id;
    package = Some package;
    limit_output = Option.value output ~default:32_000;
  }

let effort values = Variant.Effort (Some values)
let effort_any = Variant.Effort None
let toggle = Variant.Toggle
let budget ?min ?max () = Variant.Budget_tokens { min; max }

let resolve_json m supports =
  Variant.resolve ~supports m
  |> List.map (fun (v : Variant.variant) ->
         Json.Object
           ([ ("id", Json.String v.id) ]
           @ (match v.settings with
              | Some settings -> [ ("settings", settings) ]
              | None -> [])
           @ match v.body with Some body -> [ ("body", body) ] | None -> []))
  |> fun items -> Json.Array items

let check_resolve label m supports expected =
  check_json label (resolve_json m supports) expected

let () =
  (* spells Messages variants for each provider *)
  check_resolve "anthropic opus-4-5"
    (model "@opencode/ai/providers/anthropic" "claude-opus-4-5")
    [ effort [ "low"; "high" ]; budget ~min:1024 () ]
    {|[{"id":"low","settings":{"effort":"low","thinking":{"type":"enabled","budgetTokens":16000}}},
       {"id":"high","settings":{"effort":"high","thinking":{"type":"enabled","budgetTokens":16000}}}]|};
  check_resolve "anthropic opus-4-8"
    (model "@opencode/ai/providers/anthropic" "claude-opus-4-8")
    [ effort [ "low"; "max" ] ]
    {|[{"id":"low","settings":{"effort":"low","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"max","settings":{"effort":"max","thinking":{"type":"adaptive","display":"summarized"}}}]|};
  check_resolve "minimax messages"
    (model "@opencode/ai/providers/minimax/messages" "MiniMax-M3")
    [ toggle ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"thinking","settings":{"thinking":{"type":"adaptive"}}}]|};
  check_resolve "moonshot messages"
    (model "@opencode/ai/providers/moonshot/messages" "k3")
    [ toggle; effort [ "low"; "high"; "max" ] ]
    {|[{"id":"low","settings":{"effort":"low"}},
       {"id":"high","settings":{"effort":"high"}},
       {"id":"max","settings":{"effort":"max"}}]|};
  check_resolve "alibaba messages"
    (model "@opencode/ai/providers/alibaba/messages" "qwen3.8-max")
    [ toggle; effort [ "low"; "medium"; "xhigh" ]; budget ~min:1024 ~max:262_144 () ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"low","settings":{"effort":"low","thinking":{"type":"enabled"}}},
       {"id":"medium","settings":{"effort":"medium","thinking":{"type":"enabled"}}},
       {"id":"xhigh","settings":{"effort":"xhigh","thinking":{"type":"enabled"}}}]|};
  check_resolve "zai-coding-plan messages"
    (model "@opencode/ai/providers/zai-coding-plan/messages" "glm-5.3")
    [ toggle; effort [ "low"; "high"; "max" ]; budget ~min:1024 () ]
    {|[{"id":"low","settings":{"effort":"low","thinking":{"type":"enabled"}}},
       {"id":"high","settings":{"effort":"high","thinking":{"type":"enabled"}}},
       {"id":"max","settings":{"effort":"max","thinking":{"type":"enabled"}}}]|}

let () =
  (* recognizes Claude version spellings and future models *)
  List.iter
    (fun id ->
      check_resolve ("claude spelling " ^ id)
        (model "@opencode/ai/providers/anthropic" id)
        [ effort_any ]
        {|[{"id":"high","settings":{"thinking":{"type":"enabled","budgetTokens":16000}}},
           {"id":"max","settings":{"thinking":{"type":"enabled","budgetTokens":31999}}}]|})
    [ "claude-sonnet-3.7"; "claude-sonnet-3-7"; "claude-3.7-sonnet"; "claude-3-7-sonnet" ];
  check_resolve "claude-opus-6"
    (model "@opencode/ai/providers/anthropic" "claude-opus-6")
    [ effort_any ]
    {|[{"id":"low","settings":{"effort":"low","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"medium","settings":{"effort":"medium","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"high","settings":{"effort":"high","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"xhigh","settings":{"effort":"xhigh","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"max","settings":{"effort":"max","thinking":{"type":"adaptive","display":"summarized"}}}]|};
  check_resolve "claude-haiku-4-5 budget"
    (model ~output:64_000 "@opencode/ai/providers/anthropic" "claude-haiku-4-5")
    [ budget ~min:1024 ~max:64_000 () ]
    {|[{"id":"high","settings":{"thinking":{"type":"enabled","budgetTokens":16000}}},
       {"id":"max","settings":{"thinking":{"type":"enabled","budgetTokens":31999}}}]|}

let () =
  (* spells SAP AI Core effort and budget variants *)
  List.iter
    (fun package ->
      let pkg = Variant.aisdk package in
      check_resolve "sap effort" (model pkg "gpt-5")
        [ effort [ "low"; "high" ] ]
        {|[{"id":"low","settings":{"modelParams":{"reasoning_effort":"low"}}},
           {"id":"high","settings":{"modelParams":{"reasoning_effort":"high"}}}]|};
      check_resolve "sap budget"
        (model ~output:20_000 pkg "gemini-2.5-flash")
        [ budget ~min:0 ~max:16_000 () ]
        {|[{"id":"high","settings":{"modelParams":{"thinkingConfig":{"includeThoughts":true,"thinkingBudget":8000}}}},
           {"id":"max","settings":{"modelParams":{"thinkingConfig":{"includeThoughts":true,"thinkingBudget":16000}}}}]|})
    [ "@jerome-benoit/sap-ai-provider-v2"; "@jerome-benoit/sap-ai-provider" ]

let () =
  (* spells Cloudflare AI Gateway variants for their upstream routes *)
  let pkg = "@opencode/ai/providers/cloudflare-ai-gateway" in
  check_resolve "cf openai" (model pkg "openai/gpt-5.4")
    [ effort [ "low"; "xhigh" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}},
       {"id":"xhigh","settings":{"reasoningEffort":"xhigh","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}}]|};
  check_resolve "cf anthropic" (model pkg "anthropic/claude-sonnet-4-6")
    [ effort [ "low"; "high" ] ]
    {|[{"id":"low","settings":{"effort":"low","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"high","settings":{"effort":"high","thinking":{"type":"adaptive","display":"summarized"}}}]|};
  check_resolve "cf xai" (model pkg "xai/grok-4.6")
    [ effort [ "low"; "high" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"high","settings":{"reasoningEffort":"high"}}]|}

let () =
  (* spells Vercel AI Gateway variants for their selected routes *)
  let pkg = "@opencode/ai/providers/vercel-ai-gateway" in
  check_resolve "vercel openai" (model pkg "openai/gpt-5.4")
    [ effort [ "low"; "xhigh" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}},
       {"id":"xhigh","settings":{"reasoningEffort":"xhigh","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}}]|};
  assert (
    List.map
      (fun (v : Variant.variant) -> v.id)
      (Variant.resolve ~supports:[ effort_any ] (model pkg "spacexai/grok-4.7"))
    = [ "low"; "medium"; "high" ]);
  check_resolve "vercel anthropic" (model pkg "anthropic/claude-sonnet-4.6")
    [ effort [ "none"; "low"; "high" ] ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"low","settings":{"effort":"low","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"high","settings":{"effort":"high","thinking":{"type":"adaptive","display":"summarized"}}}]|};
  check_resolve "vercel meta" (model pkg "meta/muse-spark-1.3")
    [ effort [ "low"; "high" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"high","settings":{"reasoningEffort":"high"}}]|};
  check_resolve "vercel alibaba budget"
    (model ~output:38_912 pkg "alibaba/qwen-3-32b")
    [ toggle; budget ~min:1 ~max:38_912 () ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"high","settings":{"thinking":{"type":"enabled","budgetTokens":19456}}},
       {"id":"max","settings":{"thinking":{"type":"enabled","budgetTokens":38911}}}]|};
  check_resolve "vercel chat"
    (model (pkg ^ "/chat") "anthropic/claude-sonnet-4.6")
    [ effort [ "high" ] ]
    {|[{"id":"high","settings":{"reasoningEffort":"high"}}]|};
  check_resolve "vercel messages"
    (model (pkg ^ "/messages") "anthropic/claude-sonnet-4.6")
    [ effort [ "high" ] ]
    {|[{"id":"high","settings":{"effort":"high","thinking":{"type":"adaptive","display":"summarized"}}}]|};
  assert (
    List.map
      (fun (v : Variant.variant) -> v.id)
      (Variant.resolve ~supports:[ effort_any ]
         (model (pkg ^ "/responses") "spacexai/grok-4.7"))
    = [ "low"; "medium"; "high" ])

let () =
  (* spells xAI Responses variants with catalog effort levels *)
  check_resolve "xai grok-4.6"
    (model "@opencode/ai/providers/xai" "grok-4.6")
    [ effort [ "low"; "medium"; "high"; "xhigh" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}},
       {"id":"medium","settings":{"reasoningEffort":"medium","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}},
       {"id":"high","settings":{"reasoningEffort":"high","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}},
       {"id":"xhigh","settings":{"reasoningEffort":"xhigh","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}}]|};
  check_resolve "xai grok-4.3"
    (model "@opencode/ai/providers/xai" "grok-4.3")
    [ effort [ "none"; "low" ] ]
    {|[{"id":"none","settings":{"reasoningEffort":"none","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}},
       {"id":"low","settings":{"reasoningEffort":"low","reasoningSummary":"auto","include":["reasoning.encrypted_content"]}}]|};
  assert (
    List.map
      (fun (v : Variant.variant) -> v.id)
      (Variant.resolve ~supports:[ effort_any ]
         (model "@opencode/ai/providers/xai" "grok-4.6"))
    = [ "low"; "medium"; "high" ])

let () =
  (* spells Chat Completions variants for direct providers *)
  check_resolve "deepseek chat"
    (model "@opencode/ai/providers/deepseek" "deepseek-v4-flash")
    [ toggle; effort [ "low"; "high"; "max" ] ]
    {|[{"id":"none","body":{"thinking":{"type":"disabled"}}},
       {"id":"low","settings":{"reasoningEffort":"low"},"body":{"thinking":{"type":"enabled"}}},
       {"id":"high","settings":{"reasoningEffort":"high"},"body":{"thinking":{"type":"enabled"}}},
       {"id":"max","settings":{"reasoningEffort":"max"},"body":{"thinking":{"type":"enabled"}}}]|};
  check_resolve "moonshot chat k3"
    (model "@opencode/ai/providers/moonshot/chat" "kimi-k3")
    [ toggle; effort [ "low"; "high"; "max" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"high","settings":{"reasoningEffort":"high"}},
       {"id":"max","settings":{"reasoningEffort":"max"}}]|};
  check_resolve "moonshot chat k2.6"
    (model "@opencode/ai/providers/moonshot/chat" "kimi-k2.6")
    [ toggle ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"thinking","settings":{"thinking":{"type":"enabled"}}}]|};
  check_resolve "alibaba chat effort"
    (model "@opencode/ai/providers/alibaba/chat" "qwen3.8-max")
    [ toggle; effort [ "low"; "medium"; "xhigh" ]; budget ~min:0 ~max:262_144 () ]
    {|[{"id":"none","settings":{"enableThinking":false}},
       {"id":"low","settings":{"enableThinking":true,"reasoningEffort":"low"}},
       {"id":"medium","settings":{"enableThinking":true,"reasoningEffort":"medium"}},
       {"id":"xhigh","settings":{"enableThinking":true,"reasoningEffort":"xhigh"}}]|};
  check_resolve "alibaba chat budget"
    (model ~output:300_000 "@opencode/ai/providers/alibaba/chat" "qwen3.7-plus")
    [ toggle; budget ~min:0 ~max:262_144 () ]
    {|[{"id":"none","settings":{"enableThinking":false}},
       {"id":"high","settings":{"enableThinking":true,"thinkingBudget":32000}},
       {"id":"max","settings":{"enableThinking":true,"thinkingBudget":63999}}]|};
  check_resolve "zai chat glm-5.3"
    (model "@opencode/ai/providers/zai/chat" "glm-5.3")
    [ toggle; effort [ "low"; "high"; "max" ] ]
    {|[{"id":"low","settings":{"thinking":{"type":"enabled","clear_thinking":false},"reasoningEffort":"low"}},
       {"id":"high","settings":{"thinking":{"type":"enabled","clear_thinking":false},"reasoningEffort":"high"}},
       {"id":"max","settings":{"thinking":{"type":"enabled","clear_thinking":false},"reasoningEffort":"max"}}]|};
  check_resolve "zai chat glm-4.7"
    (model "@opencode/ai/providers/zai/chat" "glm-4.7")
    [ toggle ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"thinking","settings":{"thinking":{"type":"enabled","clear_thinking":false}}}]|}

let () =
  (* Bedrock Converse *)
  check_resolve "bedrock claude budget"
    (model ~output:64_000 "@opencode/ai/providers/amazon-bedrock"
       "us.anthropic.claude-haiku-4-5-20251001-v1:0")
    [ budget ~min:1024 () ]
    {|[{"id":"high","settings":{"thinking":{"type":"enabled","budgetTokens":16000}}},
       {"id":"max","settings":{"thinking":{"type":"enabled","budgetTokens":31999}}}]|};
  let supports = [ effort [ "low"; "xhigh" ] ] in
  check_resolve "bedrock grok"
    (model "@opencode/ai/providers/amazon-bedrock" "us.xai.grok-4.6")
    supports
    {|[{"id":"low","body":{"additionalModelRequestFields":{"reasoning":{"effort":"low"}}}},
       {"id":"xhigh","body":{"additionalModelRequestFields":{"reasoning":{"effort":"xhigh"}}}}]|};
  check_resolve "bedrock nova"
    (model "@opencode/ai/providers/amazon-bedrock" "us.amazon.nova-2-lite-v1:0")
    supports
    {|[{"id":"low","body":{"additionalModelRequestFields":{"reasoningConfig":{"type":"enabled","maxReasoningEffort":"low"}}}},
       {"id":"xhigh","body":{"additionalModelRequestFields":{"reasoningConfig":{"type":"enabled","maxReasoningEffort":"xhigh"}}}}]|}

let () =
  (* caps Alibaba thinking budget variants at 64k *)
  let supports = [ toggle; budget () ] in
  check_resolve "alibaba chat kimi budget"
    (model ~output:262_144 "@opencode/ai/providers/alibaba/chat" "kimi-k2.6")
    supports
    {|[{"id":"none","settings":{"enableThinking":false}},
       {"id":"high","settings":{"enableThinking":true,"thinkingBudget":32000}},
       {"id":"max","settings":{"enableThinking":true,"thinkingBudget":63999}}]|};
  check_resolve "alibaba messages kimi budget"
    (model ~output:262_144 "@opencode/ai/providers/alibaba/messages" "kimi-k2.6")
    supports
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"high","settings":{"thinking":{"type":"enabled","budgetTokens":32000}}},
       {"id":"max","settings":{"thinking":{"type":"enabled","budgetTokens":63999}}}]|};
  check_resolve "alibaba chat kimi-k2.5 budget"
    (model ~output:32_768 "@opencode/ai/providers/alibaba/chat" "kimi-k2.5")
    supports
    {|[{"id":"none","settings":{"enableThinking":false}},
       {"id":"high","settings":{"enableThinking":true,"thinkingBudget":16384}},
       {"id":"max","settings":{"enableThinking":true,"thinkingBudget":32767}}]|}

let () =
  (* spells Workers AI thinking controls through the chat template *)
  let pkg = "@opencode/ai/providers/cloudflare-workers-ai" in
  check_resolve "workers deepseek"
    (model pkg "@cf/deepseek-ai/deepseek-v4-flash-0731")
    [ effort [ "none"; "low"; "high"; "max" ] ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"enable_thinking":false,"thinking":false}}},
       {"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"high","settings":{"reasoningEffort":"high"}},
       {"id":"max","settings":{"reasoningEffort":"max"}}]|};
  check_resolve "workers glm" (model pkg "@cf/zai-org/glm-4.7-flash") [ toggle ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"enable_thinking":false,"thinking":false}}},
       {"id":"thinking","body":{"chat_template_kwargs":{"enable_thinking":true,"thinking":true}}}]|};
  check_resolve "workers qwen" (model pkg "@cf/qwen/qwen3.8-27b")
    [ toggle; effort [ "low"; "medium"; "xhigh" ] ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"enable_thinking":false,"thinking":false}}},
       {"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"medium","settings":{"reasoningEffort":"medium"}},
       {"id":"xhigh","settings":{"reasoningEffort":"xhigh"}}]|}

let () =
  (* spells Cohere native thinking and compatibility effort variants *)
  check_resolve "cohere native"
    (model ~output:32_000 "@opencode/ai/providers/cohere" "command-a-reasoning-08-2025")
    [ toggle; budget ~min:1 () ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"high","settings":{"thinking":{"type":"enabled","tokenBudget":16000}}},
       {"id":"max","settings":{"thinking":{"type":"enabled","tokenBudget":31999}}}]|};
  check_resolve "cohere chat"
    (model "@opencode/ai/providers/cohere/chat" "north-mini-code-1-0")
    [ effort [ "none"; "high" ] ]
    {|[{"id":"none","settings":{"reasoningEffort":"none"}},
       {"id":"high","settings":{"reasoningEffort":"high"}}]|}

let () =
  (* spells Chat Completions variants for hosting providers *)
  check_resolve "digitalocean"
    (model ~provider_id:"digitalocean" "@opencode/ai/providers/digitalocean"
       "openai-gpt-5-nano")
    [ effort [ "minimal"; "low"; "medium"; "high" ] ]
    {|[{"id":"minimal","settings":{"reasoningEffort":"minimal"}},
       {"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"medium","settings":{"reasoningEffort":"medium"}},
       {"id":"high","settings":{"reasoningEffort":"high"}}]|};
  let compatible = "@opencode/ai/providers/openai-compatible" in
  check_resolve "nvidia deepseek"
    (model ~provider_id:"nvidia" compatible "deepseek-ai/deepseek-v4-pro")
    [ effort [ "none"; "high"; "max" ] ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"thinking":false}}},
       {"id":"high","body":{"chat_template_kwargs":{"thinking":true,"reasoning_effort":"high"}}},
       {"id":"max","body":{"chat_template_kwargs":{"thinking":true,"reasoning_effort":"max"}}}]|};
  check_resolve "nvidia kimi-k2.6"
    (model ~provider_id:"nvidia" compatible "moonshotai/kimi-k2.6")
    [ effort [ "none"; "low"; "high"; "max" ] ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"thinking":false}}},
       {"id":"thinking","body":{"chat_template_kwargs":{"thinking":true}}}]|};
  check_resolve "nvidia kimi-k3"
    (model ~provider_id:"nvidia" compatible "moonshotai/kimi-k3")
    [ toggle; effort [ "low"; "high"; "max" ] ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"thinking":false}}},
       {"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"high","settings":{"reasoningEffort":"high"}},
       {"id":"max","settings":{"reasoningEffort":"max"}}]|};
  check_resolve "nvidia minimax"
    (model ~provider_id:"nvidia" compatible "minimaxai/minimax-m3")
    [ toggle ]
    {|[{"id":"none","body":{"chat_template_kwargs":{"thinking_mode":"disabled"}}},
       {"id":"thinking","body":{"chat_template_kwargs":{"thinking_mode":"enabled"}}}]|};
  check_resolve "baseten glm"
    (model "@opencode/ai/providers/baseten" "zai-org/GLM-5.2")
    [ effort [ "none"; "high"; "max" ] ]
    {|[{"id":"none","settings":{"reasoningEffort":"none"},"body":{"chat_template_args":{"enable_thinking":false}}},
       {"id":"high","settings":{"reasoningEffort":"high"},"body":{"chat_template_args":{"enable_thinking":true}}},
       {"id":"max","settings":{"reasoningEffort":"max"},"body":{"chat_template_args":{"enable_thinking":true}}}]|};
  check_resolve "baseten kimi"
    (model "@opencode/ai/providers/baseten" "moonshotai/Kimi-K2.6")
    [ toggle ]
    {|[{"id":"none","body":{"chat_template_args":{"enable_thinking":false}}},
       {"id":"thinking","body":{"chat_template_args":{"enable_thinking":true}}}]|};
  check_resolve "deepinfra glm"
    (model "@opencode/ai/providers/deepinfra" "zai-org/GLM-5.2")
    [ toggle; effort [ "low"; "high"; "xhigh" ] ]
    {|[{"id":"none","body":{"reasoning":{"enabled":false}}},
       {"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"high","settings":{"reasoningEffort":"high"}},
       {"id":"xhigh","settings":{"reasoningEffort":"xhigh"}}]|}

let () =
  (* spells GitLab Duo variants for gitlab-ai-provider routes *)
  let pkg = Variant.aisdk "gitlab-ai-provider" in
  let gitlab ?output id = model ?output ~provider_id:"gitlab" pkg id in
  check_resolve "gitlab opus-5-5" (gitlab "duo-chat-opus-5-5")
    [ effort [ "low"; "medium"; "high"; "xhigh"; "max" ] ]
    {|[{"id":"low","settings":{"thinking":{"type":"adaptive","effort":"low"}}},
       {"id":"medium","settings":{"thinking":{"type":"adaptive","effort":"medium"}}},
       {"id":"high","settings":{"thinking":{"type":"adaptive","effort":"high"}}},
       {"id":"xhigh","settings":{"thinking":{"type":"adaptive","effort":"xhigh"}}},
       {"id":"max","settings":{"thinking":{"type":"adaptive","effort":"max"}}}]|};
  check_resolve "gitlab sonnet-5" (gitlab "duo-chat-sonnet-5")
    [ toggle; effort [ "low"; "max" ] ]
    {|[{"id":"none","settings":{"thinking":{"type":"disabled"}}},
       {"id":"low","settings":{"thinking":{"type":"adaptive","effort":"low"}}},
       {"id":"max","settings":{"thinking":{"type":"adaptive","effort":"max"}}}]|};
  check_resolve "gitlab fable" (gitlab "duo-chat-fable-5-1")
    [ toggle; effort [ "high" ] ]
    {|[{"id":"high","settings":{"thinking":{"type":"adaptive","effort":"high"}}}]|};
  check_resolve "gitlab opus-4-5" (gitlab ~output:64_000 "duo-chat-opus-4-5")
    [ effort_any ]
    {|[{"id":"high","settings":{"thinking":{"type":"enabled","budgetTokens":16000}}},
       {"id":"max","settings":{"thinking":{"type":"enabled","budgetTokens":31999}}}]|};
  check_resolve "gitlab gpt-6-sol" (gitlab "duo-chat-gpt-6-sol")
    [ effort [ "none"; "low"; "max" ] ]
    {|[{"id":"none","settings":{"reasoningEffort":"none"}},
       {"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"max","settings":{"reasoningEffort":"max"}}]|};
  check_resolve "gitlab codex" (gitlab "duo-chat-gpt-5-3-codex")
    [ effort [ "low" ] ]
    {|[{"id":"low","settings":{"reasoningEffort":"low"}}]|};
  check_resolve "gitlab no supports" (gitlab "duo-chat-gpt-5-4") [] {|[]|};
  check_resolve "gitlab workflow" (gitlab "duo-workflow-opus-5-5")
    [ effort_any ] {|[]|}

let () =
  (* spells reasoning variants for every bundled native package *)
  let supports = [ toggle; effort_any; budget () ] in
  let media_suffix name =
    List.exists
      (fun suffix ->
        let n = String.length suffix in
        String.length name >= n
        && String.sub name (String.length name - n) n = suffix)
      [ "/images"; "/videos"; "/decisions"; "/embeddings"; "/speech";
        "/transcriptions" ]
  in
  let missing =
    List.filter
      (fun package ->
        package <> "@opencode/ai/providers/opencode"
        && (not (media_suffix package))
        && Variant.resolve ~supports (model ~output:32_000 package "test-model")
           = [])
      Provider_packages.all
  in
  if missing <> [] then begin
    Printf.eprintf "packages without variants: %s\n"
      (String.concat ", " missing);
    assert false
  end

let () =
  (* spells Mantle variants for the API each model is routed through *)
  check_resolve "mantle messages"
    (model "@opencode/ai/providers/amazon-bedrock/mantle/messages"
       "anthropic.claude-opus-4-8")
    [ effort [ "low"; "max" ] ]
    {|[{"id":"low","settings":{"effort":"low","thinking":{"type":"adaptive","display":"summarized"}}},
       {"id":"max","settings":{"effort":"max","thinking":{"type":"adaptive","display":"summarized"}}}]|};
  check_resolve "mantle chat"
    (model "@opencode/ai/providers/amazon-bedrock/mantle/chat" "openai.gpt-oss-120b")
    [ effort_any ]
    {|[{"id":"low","settings":{"reasoningEffort":"low"}},
       {"id":"medium","settings":{"reasoningEffort":"medium"}},
       {"id":"high","settings":{"reasoningEffort":"high"}}]|}

let () =
  (* Google Interactions thinking levels / toggle-only *)
  List.iter
    (fun package ->
      check_resolve "interactions effort" (model package "gemini-3.5-pro")
        [ effort [ "low"; "high" ] ]
        {|[{"id":"low","settings":{"thinkingLevel":"low","thinkingSummaries":"auto"}},
           {"id":"high","settings":{"thinkingLevel":"high","thinkingSummaries":"auto"}}]|})
    [ "@opencode/ai/providers/google/interactions";
      "@opencode/ai/providers/google-vertex/interactions" ];
  let package = "@opencode/ai/providers/google/interactions" in
  check_resolve "interactions toggle-only" (model package "gemma-4-31b-it")
    (Variant.supports (json {|{"supported":true,"toggle":true}|}))
    {|[{"id":"none","settings":{"thinkingLevel":"minimal"}},
       {"id":"thinking","settings":{"thinkingLevel":"high","thinkingSummaries":"auto"}}]|};
  check_resolve "interactions budget no toggle" (model package "gemini-2.5-flash")
    (Variant.supports
       (json {|{"supported":true,"toggle":true,"budget":{"min":0,"max":24576}}|}))
    {|[]|}

let () =
  (* reads models.dev v2 reasoning as variant support *)
  assert (Variant.supports (json {|{"supported":false}|}) = []);
  assert (Variant.supports (json {|{"supported":true}|}) = []);
  assert (
    Variant.supports
      (json
         {|{"supported":true,"toggle":true,"effort":["default","low"],"budget":{"min":1024,"max":8000}}|})
    = [ Toggle; Effort (Some [ "low" ]);
        Budget_tokens { min = Some 1024; max = Some 8000 } ])

(* ---------- config/model.test.ts ---------- *)

let () =
  (* normalizes short and explicit model selections *)
  (match Config_model.decode (Json.String "openrouter/openai/gpt-5#high") with
   | Ok selection ->
       assert (selection.provider_id = "openrouter");
       assert (selection.model = "openai/gpt-5");
       assert (selection.variant = Some "high")
   | Error _ -> assert false);
  (match
     Config_model.decode
       (json {|{"providerID":"anthropic","model":"claude-sonnet","variant":"high"}|})
   with
   | Ok selection ->
       assert (selection.provider_id = "anthropic");
       assert (selection.model = "claude-sonnet");
       assert (selection.variant = Some "high")
   | Error _ -> assert false);
  (* rejects malformed selections and reserved fragments *)
  assert (Result.is_error (Config_model.decode (Json.String "gpt-5")));
  assert (Result.is_error (Config_model.decode (Json.String "openai/gpt-5#")));
  assert (
    Result.is_error
      (Config_model.decode
         (json {|{"providerID":"openai","model":"gpt-5#high"}|})))

(* ---------- state-group.test.ts ---------- *)

module State = Plugin_transform.State

(* transform returns a dispose thunk; most cases ignore it. *)
let transform_ignore state update =
  ignore (State.transform state update : unit -> unit)

type values = { mutable values : string list }
type counter = { mutable value : int }

let () =
  (* detaches every registration of a failed group and refreshes
     every affected domain *)
  let notices = ref [] in
  let failures = ref [] in
  let refresh = ref (fun () -> ()) in
  let fail = ref false in
  let calls = ref 0 in
  let grouped =
    State.group (fun failure changed ->
        failures := failure :: !failures;
        refresh := changed)
  in
  let make name =
    State.create ~name
      ~initial:(fun () -> { values = [] })
      ~editor:(fun value -> value)
      ~notify:(fun _ -> notices := name :: !notices)
      ()
  in
  let first = make "first" in
  let second = make "second" in
  ignore
    (transform_ignore first (fun editor ->
         editor.values <- editor.values @ [ "healthy" ]));
  let registration =
    State.with_group grouped (fun () ->
        State.transform first (fun editor ->
            editor.values <- editor.values @ [ "grouped" ]))
  in
  ignore
    (State.with_group grouped (fun () ->
         transform_ignore first (fun editor ->
             editor.values <- editor.values @ [ "also grouped" ])));
  ignore
    (State.with_group grouped (fun () ->
         transform_ignore second (fun editor ->
             incr calls;
             editor.values <- editor.values @ [ "partial" ];
             if !fail then failwith "broken")));
  let before = State.get first in
  notices := [];
  fail := true;
  State.reload second;
  assert ((State.get first).values = [ "healthy" ]);
  assert ((State.get second).values = []);
  assert (before.values = [ "healthy"; "grouped"; "also grouped" ]);
  assert (List.length !failures = 1);
  assert ((List.hd !failures).state = "second");
  assert (!calls = 2);
  notices := [];
  (* The group deduplicates its domain notifications. *)
  !refresh ();
  assert (List.sort compare !notices = [ "first"; "second" ]);
  registration ();
  assert (List.length !notices = 2);
  ignore
    (State.with_group grouped (fun () ->
         transform_ignore first (fun editor ->
             editor.values <- editor.values @ [ "resurrected" ])));
  assert ((State.get first).values = [ "healthy" ]);
  assert (List.length !failures = 1)

let () =
  (* restarts an outer candidate when a nested read disables one of
     its contributors *)
  let fail = ref false in
  let grouped = State.group (fun _ _ -> ()) in
  let make () =
    State.create ~initial:(fun () -> { value = 0 }) ~editor:(fun v -> v) ()
  in
  let inner = make () in
  let outer = make () in
  ignore
    (State.with_group grouped (fun () ->
         transform_ignore outer (fun editor -> editor.value <- editor.value + 10)));
  ignore
    (State.with_group grouped (fun () ->
         transform_ignore inner (fun editor ->
             editor.value <- 5;
             if !fail then failwith "inner failed")));
  ignore
    (transform_ignore outer (fun editor ->
         editor.value <- editor.value + (State.get inner).value + 1));
  assert ((State.get outer).value = 16);
  fail := true;
  State.batch (fun () ->
      State.reload inner;
      State.reload outer;
      assert ((State.get outer).value = 1);
      assert ((State.get inner).value = 0))

let () =
  (* disables multiple failing groups once each before publishing a
     complete fold *)
  let reported = ref [] in
  let first = State.group (fun _ _ -> reported := !reported @ [ "first" ]) in
  let second = State.group (fun _ _ -> reported := !reported @ [ "second" ]) in
  let state =
    State.create ~initial:(fun () -> { values = [] }) ~editor:(fun v -> v) ()
  in
  State.batch (fun () ->
      ignore
        (State.with_group first (fun () ->
             transform_ignore state (fun editor ->
                 editor.values <- editor.values @ [ "first" ];
                 failwith "first failed")));
      ignore
        (State.with_group second (fun () ->
             transform_ignore state (fun editor ->
                 editor.values <- editor.values @ [ "second" ];
                 failwith "second failed")));
      ignore
        (transform_ignore state (fun editor ->
             editor.values <- editor.values @ [ "healthy" ])));
  assert ((State.get state).values = [ "healthy" ]);
  assert (!reported = [ "first"; "second" ]);
  State.reload state;
  assert (!reported = [ "first"; "second" ])

let () =
  (* does not disable a group for a notification failure after
     successful replay *)
  let reported = ref 0 in
  let fail = ref true in
  let grouped = State.group (fun _ _ -> incr reported) in
  let state =
    State.create ~initial:(fun () -> { value = 0 }) ~editor:(fun v -> v)
      ~notify:(fun _ -> if !fail then failwith "observer failed")
      ()
  in
  (try
     ignore
       (State.with_group grouped (fun () ->
            transform_ignore state (fun editor ->
                editor.value <- editor.value + 1)))
   with Failure _ -> ());
  assert (!reported = 0);
  assert ((State.get state).value = 1);
  fail := false;
  State.reload state;
  assert ((State.get state).value = 1)

(* ---------- form.test.ts ---------- *)

let fields_of text =
  match json text with Json.Array fields -> fields | _ -> assert false

let answer_of text =
  match json text with Json.Object fields -> fields | _ -> assert false

let form_state_json entry = entry.Session_deep.state

let () =
  (* validates absolute URI formats without restricting schemes *)
  let fields = fields_of {|[{"key":"uri","type":"string","format":"uri"}]|} in
  assert (
    Session_deep.validate_answer fields
      (answer_of {|{"uri":"https://example.com/path"}|})
    = None);
  assert (
    Session_deep.validate_answer fields
      (answer_of {|{"uri":"mailto:user@example.com"}|})
    = None);
  assert (
    Session_deep.validate_answer fields (answer_of {|{"uri":"relative/path"}|})
    = Some "Expected URI for form field: uri");
  assert (
    Session_deep.validate_answer fields (answer_of {|{"uri":"://invalid"}|})
    = Some "Expected URI for form field: uri")

let create_form state ?id ~session_id ~title fields =
  match
    Session_deep.form_create state ~id ~session_id ~title ~metadata:None ~fields
  with
  | Ok entry -> entry
  | Error _ -> assert false

let reply_error state id answer =
  match Session_deep.form_reply state ~id ~answer with
  | Error (Session_deep.Form_invalid_answer message) -> message
  | _ -> assert false

let () =
  (* returns a terminal cancelled state from ask; supports the
     temporary global mcp elicitation owner *)
  let state = Session_deep.make_state () in
  let created =
    create_form state ~id:"frm_test" ~session_id:"ses_test"
      ~title:"Test form"
      (fields_of {|[{"key":"name","type":"string","required":true}]|})
  in
  assert (
    Session_deep.form_cancel state ~id:created.form_id ~message:None = Ok ());
  check_json "cancelled state" (form_state_json created)
    {|{"status":"cancelled"}|};
  let state = Session_deep.make_state () in
  let created =
    create_form state ~session_id:"global" ~title:"MCP input"
      (fields_of {|[{"key":"name","type":"string","required":true}]|})
  in
  assert (created.session_id = "global");
  assert (created.title = "MCP input");
  assert (
    List.map
      (fun entry -> entry.Session_deep.form_id)
      (Session_deep.form_list state ~session_id:"global" ())
    = [ created.form_id ]);
  assert (Session_deep.form_list state ~session_id:"other" () = []);
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"name":"Ava"}|})
    = Ok ());
  check_json "answered state" (form_state_json created)
    {|{"status":"answered","answer":{"name":"Ava"}}|};
  let external_only =
    create_form state ~session_id:"global" ~title:"External setup"
      (fields_of
         {|[{"key":"setup","type":"external","url":"https://example.com/setup"}]|})
  in
  assert (
    Session_deep.form_reply state ~id:external_only.form_id
      ~answer:(answer_of {|{"setup":true}|})
    = Ok ());
  check_json "external answered" (form_state_json external_only)
    {|{"status":"answered","answer":{"setup":true}}|}

let () =
  (* gates required fields and rejects inactive answers via when *)
  let state = Session_deep.make_state () in
  let created =
    create_form state ~session_id:"global" ~title:"Conditional form"
      (fields_of
         {|[{"key":"confirm","type":"boolean","required":true},
            {"key":"reason","type":"string","required":true,
             "when":[{"key":"confirm","op":"eq","value":false}]}]|})
  in
  assert (
    reply_error state created.form_id
      (answer_of {|{"confirm":true,"reason":"x"}|})
    = "Form field is not active: reason");
  assert (
    reply_error state created.form_id (answer_of {|{"confirm":false}|})
    = "Missing required form field: reason");
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"confirm":false,"reason":"not ready"}|})
    = Ok ());
  check_json "conditional answered" (form_state_json created)
    {|{"status":"answered","answer":{"confirm":false,"reason":"not ready"}}|}

let multiselect_fields when_op =
  fields_of
    (Printf.sprintf
       {|[{"key":"langs","type":"multiselect",
          "options":[{"value":"go","label":"Go"},{"value":"ts","label":"TypeScript"}]},
         {"key":"note","type":"string","required":true,
          "when":[{"key":"langs","op":"%s","value":"go"}]}]|}
       when_op)

let () =
  (* evaluates when against multiselect answers as inclusion *)
  let state = Session_deep.make_state () in
  let fields =
    fields_of
      {|[{"key":"langs","type":"multiselect",
         "options":[{"value":"go","label":"Go"},{"value":"ts","label":"TypeScript"}]},
        {"key":"goVersion","type":"string","required":true,
         "when":[{"key":"langs","op":"eq","value":"go"}]}]|}
  in
  let created =
    create_form state ~session_id:"global" ~title:"Multiselect form"
      fields
  in
  assert (
    reply_error state created.form_id (answer_of {|{"langs":["go","ts"]}|})
    = "Missing required form field: goVersion");
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"langs":["ts"]}|})
    = Ok ());
  check_json "multiselect answered" (form_state_json created)
    {|{"status":"answered","answer":{"langs":["ts"]}}|};
  (* evaluates neq against multiselect answers as non-inclusion *)
  let created =
    create_form state ~session_id:"global" ~title:"Selection form"
      (multiselect_fields "neq")
  in
  assert (
    reply_error state created.form_id (answer_of {|{"langs":["ts"]}|})
    = "Missing required form field: note");
  (* an answered-but-empty multiselect also satisfies neq *)
  assert (
    reply_error state created.form_id (answer_of {|{"langs":[]}|})
    = "Missing required form field: note");
  assert (
    reply_error state created.form_id
      (answer_of {|{"langs":["go"],"note":"x"}|})
    = "Form field is not active: note");
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"langs":["go"]}|})
    = Ok ());
  check_json "neq answered" (form_state_json created)
    {|{"status":"answered","answer":{"langs":["go"]}}|}

let () =
  (* requires every when condition to match and treats empty when
     as active *)
  let state = Session_deep.make_state () in
  let created =
    create_form state ~session_id:"global" ~title:"Dependent form"
      (fields_of
         {|[{"key":"a","type":"boolean"},{"key":"b","type":"boolean"},
            {"key":"x","type":"string","required":true,
             "when":[{"key":"a","op":"eq","value":true},
                     {"key":"b","op":"eq","value":true}]},
            {"key":"z","type":"string","required":true,"when":[]}]|})
  in
  assert (
    reply_error state created.form_id
      (answer_of {|{"a":true,"b":true,"z":"ok"}|})
    = "Missing required form field: x");
  assert (
    reply_error state created.form_id
      (answer_of {|{"a":true,"b":false,"x":"nope","z":"ok"}|})
    = "Form field is not active: x");
  assert (
    reply_error state created.form_id (answer_of {|{"a":true,"b":false}|})
    = "Missing required form field: z");
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"a":true,"b":false,"z":"ok"}|})
    = Ok ());
  check_json "dependent answered" (form_state_json created)
    {|{"status":"answered","answer":{"a":true,"b":false,"z":"ok"}}|}

let () =
  (* treats unanswered when references as false and cascades
     inactivity *)
  let state = Session_deep.make_state () in
  let created =
    create_form state ~session_id:"global" ~title:"Cascading form"
      (fields_of
         {|[{"key":"a","type":"boolean"},
            {"key":"b","type":"string",
             "when":[{"key":"a","op":"eq","value":true}]},
            {"key":"c","type":"string","required":true,
             "when":[{"key":"b","op":"neq","value":"x"}]}]|})
  in
  assert (
    reply_error state created.form_id (answer_of {|{"a":false,"b":"yes"}|})
    = "Form field is not active: b");
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"a":false}|})
    = Ok ());
  check_json "cascading answered" (form_state_json created)
    {|{"status":"answered","answer":{"a":false}}|}

let () =
  (* rejects invalid when definitions at creation *)
  let state = Session_deep.make_state () in
  let create_error fields =
    match
      Session_deep.form_create state ~id:None ~session_id:"global"
        ~title:"Invalid form" ~metadata:None ~fields
    with
    | Error (Session_deep.Form_invalid message) -> message
    | _ -> assert false
  in
  assert (
    create_error
      (fields_of
         {|[{"key":"b","type":"string",
             "when":[{"key":"missing","op":"eq","value":"x"}]}]|})
    = "Form field condition must reference an earlier field: b -> missing");
  assert (
    create_error
      (fields_of {|[{"key":"a","type":"string"},{"key":"a","type":"string"}]|})
    = "Duplicate form field key: a");
  assert (
    create_error
      (fields_of
         {|[{"key":"a","type":"external","url":"https://example.com"},
            {"key":"a","type":"string"}]|})
    = "Duplicate form field key: a");
  assert (
    create_error
      (fields_of
         {|[{"key":"a","type":"boolean"},
            {"key":"b","type":"string",
             "when":[{"key":"a","op":"eq","value":"yes"}]}]|})
    = "Form field condition value must be a boolean: b -> a");
  assert (
    create_error
      (fields_of
         {|[{"key":"a","type":"string","options":[{"value":"x","label":"X"}]},
            {"key":"b","type":"string",
             "when":[{"key":"a","op":"eq","value":"y"}]}]|})
    = "Form field condition value must be one of the field's options: b -> a")

let () =
  (* requires external field acknowledgements *)
  let state = Session_deep.make_state () in
  let created =
    create_form state ~session_id:"global" ~title:"External setup"
      (fields_of
         {|[{"key":"authorization","type":"external",
             "url":"https://example.com/setup","title":"Open setup"},
            {"key":"name","type":"string","required":true}]|})
  in
  List.iter
    (fun answer ->
      assert (
        reply_error state created.form_id (answer_of answer)
        = "External form field must be acknowledged: authorization"))
    [ {|{"name":"Ava"}|}; {|{"authorization":false,"name":"Ava"}|};
      {|{"authorization":"yes","name":"Ava"}|} ];
  assert (
    Session_deep.form_reply state ~id:created.form_id
      ~answer:(answer_of {|{"authorization":true,"name":"Ava"}|})
    = Ok ());
  check_json "external ack answered" (form_state_json created)
    {|{"status":"answered","answer":{"authorization":true,"name":"Ava"}}|}
(* The remaining form.test.ts cases (created/replied event
   publication failure cleanup) exercise the Effect bus harness;
   the synchronous form store has no publication step to fail. *)

let () = print_endline "test_ut_core9 ok"
