# Free 请求体审计（Responses / Chat / Messages）

原版只读纯文本核对：`packages/ai/src/protocols/openai-chat.ts`、
`open-responses.ts`、`openai-responses.ts`、`anthropic-messages.ts`、
`utils/open-responses-options.ts`、`shared.ts`（promptCacheKey）、
`cache-policy.ts`、`providers/opencode.ts`、
`providers/open-responses-options.ts`（statelessResponses）、
`providers/openai-options.ts`、`core/src/session/model-request.ts`
（outputLimit、affinity、headers 由 audit-headers 线负责）。
未编译/运行原版源码，未真实联网。

## 发现并修复的差异

### Responses（muse-ember-1.1-free 等 @ai-sdk/openai free 模型）

1. **缺 stateless 默认**：原版 opencode/openai/openai-compatible 的
   Responses 路由注入 `store: false` +
   `include: ["reasoning.encrypted_content"]`
   （statelessResponses）。我们此前两者都不发。已修：
   runner_routing 默认注入，settings/overlay 显式值可覆盖。
2. **prompt_cache_key 形状**：原版 affinity 为
   `ses_<64hex>` 时剥前缀得 64 hex，再钳制 64 字符。我们此前发
   完整 session_id（含 `ses_`，68 字符，超 OpenAI 64 上限）。
   已修 `Runner_provider.prompt_cache_key`。
3. **native options 未提取**：metadata、safetyIdentifier、
   streamOptions.includeObfuscation、topLogprobs、maxToolCalls、
   include 此前不从 settings/overlay 读取；parallelToolCalls 只读
   settings 不读 overlay。已补齐提取。
4. reasoning：effort/summary 仅在 variant/settings 给出时发；
   gpt-5 系默认 medium/auto 只对含 gpt-5 的 model id 生效，
   free 模型不触发，与原版一致（未改）。
5. service_tier / truncation / text.verbosity / metadata 默认
   不发，与原版一致。

### Chat（deepseek/nemotron 等 openai-compatible free 模型）

1. **max tokens 字段名**：原版 detectMaxTokensField 按
   provider/baseURL 选 `max_tokens`（deepseek/moonshot/together/
   zai/nvidia/cerebras/chutes/cloudflare 等）或
   `max_completion_tokens`（其余，含 opencode 网关）。我们此前
   恒发 `max_completion_tokens`。已修，runner 传入 base_url。
2. **tools strict**：原版默认 `strict: false`，仅
   moonshot/together/cloudflare-ai-gateway/nvidia 省略。我们此前
   Chat 工具不带 strict。已修。
3. **store**：原版仅 openai/azure provider 或 api.openai.com/
   azure 域名发显式 `store: false`（options.store 可覆盖），
   opencode 网关不发。我们此前按 provider 名判断、无 baseURL
   判断、不支持覆盖。已修。
4. **lowerOptions 缺失**：prompt_cache_key（仅
   supportsPromptCacheKey 明确允许时，默认不发）、verbosity、
   service_tier、parallel_tool_calls（仅有 tools 时）、metadata、
   safety_identifier 此前 Chat 路径全部不发。已补齐提取与发送。
5. stream_options.include_usage 默认 true、tool_choice 默认不发、
   temperature/top_p/penalties/seed/stop 默认不发，与原版一致。

### Messages（anthropic 包 free 模型）

1. **cache_control 自动断点缺失**：原版 cache policy 默认 auto，
   在最后一个 tool、第一个与最后一个 system part、会话尾部
   放 `cache_control: {type: "ephemeral"}`（上限 4）。我们此前
   一个都不发。已修（provider_anthropic cache_auto 默认开）。
2. **metadata / service_tier / output_config.effort 未提取**：
   此前 runner 不读、body 不发。已补齐。
3. thinking：settings.thinking 形状映射与 budget 拟合已有；
   overlay.thinking 走 body overlay 原样合并。max_tokens 默认
   32000（DEFAULT_MAX_TOKENS）与原版一致，但 runner 恒传
   output_limit，见下。

## 核对一致（未改）

- temperature 无默认注入：原版 request.temperature 未设置即省略，
  agent/variant settings 给出才发；我们一致，且
  capabilities.temperature=false 时强制省略。
- max tokens 计算：min(catalog limit.output 或 32000, 256000)
  与原版 outputLimit 无 inputTokens 时一致。
- tool_choice：无显式选择不发（不发 "auto"）；无 tools 不发
  tool_choice；parallel 默认不发。
- stream 恒 true；Responses max_output_tokens、Chat
  max_*_tokens、Messages max_tokens 字段名各自正确。
- reasoning_effort（Chat）/ reasoning.effort+summary（Responses）
  仅 variant/settings 给出时发。

## 剩余差距

- outputLimit 的 inputTokens 拟合（context 窗口留白 1%、
  估计误差 15%、下限 1024）未接：runner request 无
  inputTokens，恒发 catalog 上限。长会话可能超窗被拒。
- settings/overlay 中的 maxTokens 覆盖 catalog 上限：原版
  shaped options 的 maxTokens 来自 outputLimit，native
  maxTokens 是否覆盖未完全核对，保留现状。
- Anthropic thinking block_binding 默认（新模型 adaptive +
  drop_block）、effort updates、context_management 未做。
- Chat cache TTL 字段（prompt_cache_retention/options）、
  reasoningField 兼容、zai tool_stream 未做。
- Responses context_management、reasoning.mode/context、
  prompt_cache_retention/options 未从 settings 提取。
- 未知 native keys 原样透传（原版 Protocol.withNative）：
  我们靠 body overlay 合并，settings 里的未知键不透传。
