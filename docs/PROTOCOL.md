# Server/protocol 契约核对记录

1:1 语义复刻 opencode（源码 HEAD `8db90e87`，只读纯文本核对）。
本小节只落契约表，不实现 HTTP server 本体。

## 路由表

- 来源：`packages/protocol/src/groups/*.ts` 中
  `HttpApiGroup.make("server.<group>")` 与
  `HttpApiEndpoint.<method>("<operation>", "<path>")`，
  共 **210** 条，逐条转写进 `lib/protocol.ml` 的 `routes`，
  含 group、method、operation 名、path 模板。
- 核心链示例（原版原文）：
  - `GET /api/session` = `session.list`（server.session）
  - `POST /api/session` = `session.create`
  - `POST /api/session/:sessionID/prompt` = `session.prompt`
  - `POST /api/session/:sessionID/interrupt` = `session.interrupt`
  - `GET /api/session/:sessionID/message` = `session.messages`（server.message）
  - `GET /api/session/:sessionID/message/:messageID` = `session.message`
  - `GET /api/event` = `event.subscribe`（server.event，SSE 流）
  - `GET /api/model` = `model.list`，`GET /api/model/default` = `model.default`
  - `GET /api/provider` = `provider.list`，
    `GET /api/provider/:providerID` = `provider.get`
  - `GET /api/agent` = `agent.list`，`GET /api/config` = `config.get`
  - `GET /api/info` = `server.info`，`POST /api/pair` = `server.pair`
- 实验路由在 `/api/experimental/...` 下，无兼容保证
  （原版 `groups/experimental.ts`：`server.experimental` 组）；
  `experimental` 字段按此前缀判定。部分实验端点的 OpenAPI
  identifier 带 `experimental.` 前缀（如 `experimental.config.update`、
  `experimental.fs.write`），与 endpoint operation 名不同，
  后续生成 OpenAPI 时需单独对齐。
- `project`/`worktree` 两组用 `root` 常量拼路径
  （`/api/project`、`/api/worktree`），已展开转写；
  `browser.tunnel` 路径来自 `BROWSER_TUNNEL_PATH`
  = `/api/experimental/browser/tunnel`。
- `packages/protocol/src/api.ts`：API 名为 `server`，全部组挂
  Authorization 与 SchemaError 中间件；location/session/form
  中间件由 server 注入。`packages/server/src/routes.ts` 与
  `handlers/*.ts` 是同一契约的服务端实现侧。

## 事件类型

- `GET /api/event` 是 SSE 流（`HttpApiSchema.StreamSse`），
  query `types` 可过滤事件类型，初始事件恒为 `server.connected`
  （data 可带 `stream` id）；慢消费者溢出即断流，断线期间事件丢失
  （原版 endpoint description）。
- `session.*` 共 55 个，来自 `packages/schema/src/session-event.ts`
  的 SessionEvent 定义，含 `session.created`、`session.text.delta`、
  `session.tool.called`、`session.execution.started/succeeded/failed/
  interrupted`、`session.compaction.*`、`session.revert.*` 等，
  顺序与原版定义一致，见 `Protocol.session_event_types`。
- 其余 server 事件来自 schema 各 event 定义：
  `session.status`/`session.idle`（session-status-event）、
  `permission.asked/replied`、`form.created/replied/cancelled`、
  `model.updated`、`provider.updated`、`agent.updated`、
  `config.updated`、`project.updated`、`command.updated`、
  `skill.updated`、`plugin.updated`、`filesystem.changed`、
  `pty.*`、`shell.*`、`credential.*`、`integration.updated`、
  `tui.*`、`installation.*`、`vcs.branch.updated`、`mcp.*` 等，
  见 `Protocol.other_event_types`。
- 插件 RPC 事件类型为开放的 `rpc.` 前缀
  （`groups/event.ts` 的 rpcEvent 模板字面量），
  `Protocol.is_event_type` 按此判定。
- 事件信封字段：`id`、可选 `metadata`、可选 `location`、
  `type`、`data`（groups/event.ts 的 fields 与各 Definition）。

## 错误

- `packages/protocol/src/errors.ts` 的 TaggedError 与
  `httpApiStatus` 共 43 个，加 `groups/worktree.ts` 的
  `WorktreeError`（400），转写为 `Protocol.errors`。
  例：`SessionNotFoundError` 404、`SessionBusyError` 409、
  `UnauthorizedError` 401、`InvalidRequestError` 400、
  `SkillLoadError`/`ProviderRequestError` 502、
  `UnsupportedModelError` 422。

## 遗留差距

- gap8-server 普查补齐：217 条路由全部有 handler 分发（此前 62+2
  条落 UnknownError）。fs.read/list/find/write/watch（ETag/Range/
  304、confinement、fuzzysort find）、vcs init/info/base/status/
  branches/diff（git 子进程）、websearch.query、rpc.call、
  job.cancel/list、skill.file、integration get/connect/oauth/
  command attempts、mcp add/remove/connect/disconnect/catalog/
  app/clientToken/client、plugin gui/check/update、push 全组、
  artifacts/automation/blob/secret 全组（flag 门控与原版一致）、
  browser.tunnel 拒绝语义、credential create/update/remove、
  project.update、permission.saved.update、session permission/
  command/skill/synthetic/shell/wait/background/environment/view/
  context/contextUsage/contextRaw/asset/log/stats/instructions/
  generate/import/export/diff。事件清单补 session.asset.* 与
  worktree.updated/resolved（ServerDefinitions 全量），durable
  区分落 Protocol.durable_event_types，错误表补
  VcsInitNotSupportedError(501)。
- 仍为近似：command/generate/websearch/rpc 的执行体走 hook
  （未接 cli 注册表，缺省按原版 not-found/unavailable 报错）；
  integration connect 不落 credential、oauth attempt 不跑真实
  授权流；mcp add/connect 只改运行时集合不真连接；artifact/
  automation/blob/secret/push 为进程内存储（原版 DB 持久化）；
  session stats/contextUsage 为 history 聚合近似；browser.tunnel
  与 mcp.client 的 WebSocket upgrade 未接 serve loop；
  hg vcs 只做 info/branches。
