# 流式一轮对齐核对

1:1 语义复刻 opencode。本节是事件层：SSE 分帧、provider 中立
流式事件、事件累积成 assistant content。未用真实 key 联网，
用 mock SSE fixture 验证。证据来自原版源码纯文本
（HEAD 8db90e87）。

## SSE 分帧

原版 `packages/ai/src/route/framing.ts` 的 `Framing.sse` /
`sseWithDone` / `sseEvents`：

- UTF-8 解码后跑 SSE 解码器，输出每个非空事件的 `data:` 载荷；
  多行 `data:` 以换行拼接，注释行忽略，`retry` 控制事件忽略。
- 空事件丢弃；代理发的 `data: null` 空 flush 丢弃；
  Vertex 伙伴模型的 `data: : keepalive` 丢弃。
- `[DONE]` 默认丢弃；`sseWithDone` 保留作流边界（如
  openai-chat 把 `[DONE]` 当 terminal）；带事件名过滤时，
  非 `message` 的具名事件即使载荷是 `[DONE]` 也保留。
- 分块可任意切分，包括切在行中间。

OCaml 实现 `lib/stream.ml` 与上面逐条一致，并带一个最小 JSON
解码器把载荷解成 `Message.json`。

## 流式事件

原版 `packages/ai/src/schema/events.ts` 的 `StreamEvent`，
按 `type` 区分：

- `step-start {index}`、`step-finish {index, reason, detail?,
  raw?, usage?, native?}`、`finish {reason, detail?, raw?,
  usage?, message?, native?}`
- `text-start {id, native?}`、`text-delta {id, text, native?}`、
  `text-end {id, text?, native?}`；reasoning 同形
  （`reasoning-start/delta/end`）。`text-end` 的 `text` 是
  权威完整值，存在时替换累积的 delta。
- `tool-input-start {id, name, namespace?, providerExecuted?,
  native?}`、`tool-input-delta {id, name, namespace?, text,
  input?}`、`tool-input-end {id, name, namespace?, native?}`、
  `tool-input-error {id, name, namespace?, raw}`（本地工具
  输入解码失败，`raw` 是原始 JSON 文本；空文本按 `{}` 解析）
- `tool-call {id, name, namespace?, input, providerExecuted?,
  native?}`、`tool-result {id, name, namespace?, result,
  providerExecuted?, native?}`
- `media {media, native?}`、`raw {data}`（`includeRaw` 时在
  解析事件之前发出的一帧原始 provider 数据）、compaction part。
- finish reason（`packages/schema/src/llm.ts`）：
  `stop`、`length`、`tool-calls`、`content-filter`、`error`、
  `unknown`；`detail` 是人类可读说明，`raw` 是 provider
  原始 finish reason。
- 未知事件/枚举值容忍忽略，不让请求失败
  （`packages/ai/AGENTS.md` forward compatibility）。

OCaml 实现 `lib/turn.ml` 的 `event` 类型与 `decode` 与上面
一致（media/compaction 本节未解码，按未知事件忽略）。

## usage 与 tokens

原版 `AI.Usage`（events.ts）：`inputTokens` 是含缓存的
总输入，`outputTokens` 含 reasoning；非重叠拆分是
`nonCachedInputTokens`、`cacheReadInputTokens`、
`cacheWriteInputTokens`、`reasoningTokens`，另有
`contextTokens`、`totalTokens`、`cost {usd, source:
provider|estimate}`、`native` 原始载荷。

落到 session 的 `TokenUsage.Info` 由
`packages/core/src/session/usage.ts` 的 `SessionUsage.tokens`
换算：`input = nonCachedInputTokens`，
`output = max(0, outputTokens - reasoningTokens)`，
`reasoning = reasoningTokens`，
`cache.read/write = cacheRead/WriteInputTokens`；缺失或
非有限值记 0，负数钳到 0。`lib/turn.ml` 的
`tokens_of_usage` 与此一致。cost 的目录定价回退与
contextTokens 尺寸调整在 usage/cost 小节接。

## 事件累积

原版 `ResponseFold`（events.ts）加 core
`session/runner/publish-stream-event.ts`：

- text/reasoning 按 id 分槽，首次出现顺序即 content 顺序；
  delta 拼接，end 的权威文本替换，`native` 后到覆盖。
- `tool-input-error` 收集进 invalid 列表，不进 content。
- `tool-call` 进 content；core 侧 tool 输入先 streaming
  累积文本，call 后转 running，provider-hosted
  `tool-result` 转 completed/error（error 类型
  `tool.execution`）。
- `finish` 带 usage 与 finish details；只有 terminal
  finish 后才有完整结果。流结束无 finish 时 loop 报错
  `The stream ended without a finish event.`
  （`packages/ai/src/loop.ts`）。
- 失败前的 partial 是已输出的 answer text；
  只有 `step-start` 到达时无 partial。

`lib/turn.ml` 的 `reduce/fold/complete/partial_text` 与上面
一致；tool content 形状用已有 `Message.assistant_content`。

## 本节实现与遗留差距

- 已实现：`lib/stream.ml`（SSE 分帧 + JSON 解码）、
  `lib/turn.ml`（事件类型/解码/累积/usage 换算）、
  `test/test_stream.ml`（mock SSE fixture、逐字节分块、
  过滤、累积、tokens、无 finish 错误）。
- 未实现：provider 协议层把各家 SSE 帧映射成中立事件
  （openai-chat/anthropic 等 protocols）、HTTP 传输与
  `run` 命令接线、tool 执行与 permission、media/compaction
  事件、cost 计算、step 多轮 loop 的工具回喂。
- `test/test_stream.ml` 未接入 `test/dune`（本节不改该
  文件），合并时需把 `test_stream` 加进 tests 名单。
