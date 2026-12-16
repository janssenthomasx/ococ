# opencode free 模型路径对齐核对

全部和 opencode 一样、不要原创。本节实现未登录（无 key）时
opencode 内置 free 模型的可用路径：provider 定义、free 识别、
免 key 可用性、catalog fetch/cache 形状（mock，不真实联网）、
默认模型选择。证据来自原版源码纯文本，未编译/运行原版源码。

## provider 定义

- catalog 快照 `packages/core/src/models-dev/snapshot.txt` 中
  `opencode` 条目：name `OpenCode`，env `["OPENCODE_API_KEY"]`，
  doc `https://opencode.ai/v2/docs/console/models/`。模型清单
  本身来自 models.dev catalog，不在本节硬编码；快照里该
  provider 有 188 个模型，其中 input 价为 0 的 60 个，多数已
  deprecated，prepare 后只剩未 deprecated 的。
- 插件 `packages/core/src/plugin/provider/opencode.ts`，id
  `opencode.provider.opencode`：integration `opencode` 名
  `OpenCode`，登录方式 OAuth device（label `OpenCode account`）
  与 key（label `API key (service account)`）。
- models.dev 插件 id `opencode.models.dev`
  （`packages/core/src/plugin/models-dev.ts`）把 catalog 的
  provider/model 注册进 provider/model 服务，deprecated 模型与
  非 text chat 模型在 prepare 阶段丢弃（已有
  `Models_catalog.prepare`）。

## free 识别

- TUI `isFreeModel`（`packages/tui/src/component/model-options.tsx`）：
  cost 列表非空且每个 input 价为 0；output/cache 价格不影响。
  OCaml `Free_models.is_free_model` 与此一致。
- core 的付费判定是补集形式 `cost.some(cost => cost.input > 0)`：
  没有 cost 行的模型在 core 里算 free。OCaml
  `Free_models.has_paid_input` 保留这一区别。

## 免 key 可用性（signed out）

`plugin/provider/opencode.ts` 两个 transform：

- provider transform：`hasKey = OPENCODE_API_KEY || 已连接
  connection || settings.apiKey`。无 key 且未禁用 free 时，
  opencode provider 的 activation 置 `enabled`，
  `settings.apiKey` 置占位符 `"public"`（保留已有 settings）。
  这样 provider 可用性（activation enabled 恒可用）不需要真实
  凭据，free 模型请求带 public key 发往 opencode inference。
- model transform：`hasKey` 同上，但 `settings.apiKey ===
  "public"` 不算 key。无真实 key 时，opencode 的付费模型
  （input 价 > 0）全部 `enabled = false`，free 模型保留。
- `OPENCODE_DISABLE_FREE_MODELS` 为 `1`/`true`（大小写不敏感）
  时：不注入 public key，且 model 服务
  （`packages/core/src/model.ts`）把 `opencode` 与
  `opencode-go` 的 free 模型从清单移除。

OCaml 对应：`Free_models.prepare`（provider → model → disable
顺序）、`available_catalog`、`available_free_models`、`access`
（Has_key / Signed_out_free / Free_disabled）。

## 默认选择

`packages/core/src/model.ts`：默认模型依次为配置默认、最近
session 模型、第一个可用 text 模型；可用清单在「只有 free
opencode 模型」时把偏好 free 模型排在前面，顺序
`big-pickle`、`deepseek-v4.1-flash-free`、
`muse-spark-1.3-contributor-free`，其余按 release 时间降序。
未登录时配置的付费模型已被禁用，默认落到偏好 free 模型。
OCaml `Free_models.default_model` 在可用 catalog 上复用
`Models_catalog.default_model` 与其 `prefer_free`。

## catalog fetch / cache 形状

`packages/core/src/models-dev.ts`：

- 默认源 `https://models.opencode.ai`，路径
  `/experimental/v2.0/api.json?type=chat,decision,image,video,realtime,embedding,transcription,speech&include=openai-codex,openai-chatgpt`；
  请求带 `User-Agent`，有 etag 时带 `If-None-Match`；非默认源
  404 时回退 `/api.json`（v1 catalog）。
- cache key `models-dev:v8:catalog`，meta key 加 `:meta`；
  TTL 5 分钟；meta 形状 `{updatedAt, digest?, etag?, version?}`，
  entry 另有 `version`、`base`（base64 gzip 的 snapshot JSON）、
  `dateCosts`。版本不符的 entry 直接淘汰。
- refresh：未 force 且 meta 为当前版本且未过 TTL 时跳过；
  只有 digest  backing 时才用 ETag 复验；304 或 body digest
  相同只更新 meta、不发 Refreshed；空 catalog 忽略并保留旧
  cache；变化才写 cache 并发 Refreshed。body digest 是
  SHA-256（`Hash.sha256`）。
- populate 优先级：显式 file > pending refresh > KV cache >
  bundled snapshot > fetch（fetch 禁用时为空）。

OCaml 对应：`fetch_request`、`decode_fetch_response`、
`should_refresh`、`revalidate_etag`、`apply_refresh`、
`choose_populate`、`body_digest`（纯 OCaml SHA-256）。传输本身
由调用方注入，本节只给形状与状态机，测试用 mock response。

## 本节实现与遗留差距

- 已实现：`lib/free_models.ml`、`test/test_free_models.ml`
  （未注册进 `test/dune`，合并时加 `test_free_models`）。
- 未接线：cli/run/TUI 调用方尚未改走 `Free_models.prepare` 与
  `default_model`；真实 catalog 拉取、KV 存储、bundled snapshot
  打包、Refreshed 事件与后台定时 refresh 未实现（形状与判定已
  备）；cache `base` 仍是 `Models_catalog` 的明文 JSON 而非
  base64 gzip；dateCosts/promotion/speeds 未展开；Console
  config（登录后 workspace providers/policy）不在本节。
- free 模型真实推理请求（public key 发往 inference 端点）待
  run/provider 接线小节用真实 catalog 验证，本节未联网。
