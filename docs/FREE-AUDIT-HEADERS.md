# Free 请求头审计（FREE-AUDIT-HEADERS）

原版只读纯文本核对，未编译/运行原版源码，未真实联网测试 free 模型。
目标：一次模型请求的全部 HTTP 头与原版逐项一致。

## 原版头来源（按组装顺序）

1. **API 头**（`packages/ai/src/route/send.ts` jsonParts）：
   `input.headers({request})` 先行，如 Anthropic Messages 的
   `anthropic-version: 2023-06-01`
   （`protocols/anthropic-messages.ts` VERSION_HEADER；compatibleApi
   默认同，meta-messages 传 undefined 例外）。
2. **request http 头**覆盖 API 头：session 配套头
   （`packages/core/src/session/model-request.ts`）：
   - `x-opencode-session-id: <session.id>`
   - `x-opencode-parent-session-id: <parentID>`（仅子 session）
   - `x-session-affinity: <affinity>`
   - `X-Session-Id: <affinity>`
   - `x-parent-session-id: <parentID>`（仅子 session）
   - `User-Agent: opencode/<channel>/<version>/<name>`
     （`core/src/app.ts` useragent）
   - `x-opencode-project: <session.projectID>`（恒有）
   - `x-opencode-session: <affinity>`
   - `x-opencode-client: <app.name>`
   affinity = `SessionAffinity.get`：parentID ?? fork.sessionID ?? id。
   provider/model/variant/agent 的 settings headers 在 core 侧合并进
   request 头（同名后者胜）。
3. **Anthropic beta**（transport prepare）：恒加
   `anthropic-beta: interleaved-thinking-2025-05-14`，与已有 beta
   去重合并；compaction/output-config/inline-tools/fast-mode/
   thinking-binding 按 body 条件追加。
4. **Auth 头**最后应用（`Auth.toEffect`，替换同名）：
   - OpenAI Chat/Responses、opencode 网关 openai 路径：
     `authorization: Bearer <key>`（free 时 key=`public`）
   - Anthropic Messages、opencode 网关 anthropic 路径：
     `x-api-key: <key>`
   - Gemini、opencode 网关 google 路径：`x-goog-api-key: <key>`
   - Bedrock：Bearer 或 SigV4 签名头；Vertex：x-goog-api-key 或
     Bearer accessToken。
5. **content-type**：`protocols/shared.ts` buildJsonPost 在调用方头
   之后强制 `content-type: application/json`；压缩时另加
   `content-encoding`（encoding 设置时）。
6. **运行时头**（Bun fetch）：Host、Accept: */*、Content-Length、
   Accept-Encoding、Connection 等由运行时生成；TLS ALPN 协商
   HTTP/2。无 Expect 头。

## 身份细节（此前假设错误，已修复）

- channel：release 构建嵌入 `latest`
  （`packages/script/src/index.ts`：有正式版本号即 latest；
  `cli/script/build.ts` define OPENCODE_CHANNEL）。
  我们此前写 `stable` —— 网关可能据此识别非官方客户端。
- name/artifact：`cli`（build.ts OPENCODE_ARTIFACT='cli'；
  `server-process.ts` name = OPENCODE_CLIENT ?? artifact）。
  我们此前默认 `opencode`。
- 因此 User-Agent 应为 `opencode/latest/2.5.1/cli`，
  `x-opencode-client: cli`（OPENCODE_CLIENT 可覆盖，空串也保留，
  与 `??` 语义一致）。
- Bun 运行时 UA 亦被 build 设为同值（execArgv --user-agent），
  catalog 等其他 fetch 同样带此 UA；我们的 catalog_fetch 已共用
  cli 的 user_agent()，随本次修复一并对齐。

## project 头细节（此前错误，已修复）

`x-opencode-project` 是 session.projectID（`core/src/project.ts`）：
- git 仓库：`sha1("git-remote:<host>/<path>")`，host 小写、path 去
  首尾斜杠与 `.git` 后缀；无 origin 时用 `<git-dir>/opencode`
  缓存 id，再无则 root commit id，最后
  `sha1("directory:<canonical>")`。
- 非 git 目录：`sha1("directory:<resolved dir>")`。
- Hash.fast = SHA-1 hex。
我们此前发 `global:<cwd>`（把本机路径明文发给网关且格式不对）。
现 `lib/project_id.ml` 实现 remote/cached/directory 三档
（root-commit 档未做，见差距）。

## 本次修复清单

1. `lib/cli.ml`：app_channel `stable`→`latest`；app_name 默认
   `opencode`→`cli`，OPENCODE_CLIENT 空串保留；project_id 改走
   Project_id.resolve；runner_config 传入 session.parentID
   （run/TUI/ACP 共用 stream_turn 与 mini 两处）。
2. `lib/runner_provider.ml`：session_headers 按原版顺序重写；
   affinity 取 parent ?? fork ?? session；子 session 补
   `x-opencode-parent-session-id`/`x-parent-session-id`；
   `x-opencode-project` 恒发（未设时回退 `global`，原版
   ID.global）。config 新增 parent_session_id/fork_session_id。
3. `lib/project_id.ml`（新）：纯 OCaml SHA-1、remote 规范化
   （https/scp/file 拒绝）、origin 解析、cached id、.git 文件
   （worktree）gitdir 解析、目录回退。
4. `lib/provider_transport.ml`：显式 `content-length`（fetch 形状），
   抑制 curl 的 `Expect: 100-continue`（此前 stdin chunked 帧会带
   Expect + Transfer-Encoding: chunked，fetch 从不这样发）；
   去掉 `--http1.1` 强制（fetch 经 ALPN 协商 HTTP/2）。
5. `test/test_free_live.ml`：UA/client 断言更新为
   `opencode/latest/2.5.1/cli` / `cli`。
6. `test/test_audit_headers.ml`（新）：root/child/fork 头集合逐字、
   transport 头顺序与 content-length/expect、SHA-1 向量、
   remote 规范化。

## 核对一致、无需改动

- Anthropic `anthropic-version: 2023-06-01` +
  `anthropic-beta: interleaved-thinking-2025-05-14`
  （lib/provider_anthropic.ml headers）。
- Auth 头按 route：chat/responses Bearer、anthropic x-api-key、
  gemini x-goog-api-key、bedrock Bearer/SigV4、vertex
  x-goog-api-key/Bearer。
- 头合并顺序：api 头 → provider/model/variant/agent headers →
  session 头 → auth → content-type 强制，与原版一致
  （session 头覆盖 settings 同名头，与 model.request hook 前的
  base 头一致；hook 可再改，我们无 hook 改头接线）。
- 无 Accept 头显式设置（curl 默认 `Accept: */*`，与 fetch 一致）。

## 差距 / 未决

- Anthropic 条件 beta（compact/output-config/inline-tools/
  fast-mode/thinking-binding）未按 body 追加；free anthropic
  模型普通一轮只用到 interleaved-thinking。
- project root-commit 档未实现（无 origin 且无 cached 时我们用
  directory hash，原版先试 root commit）；hg 仓库未处理。
- fork affinity 已备 config 字段，cli 尚无 fork session 数据喂入。
- 运行时头差异无法用 curl 完全消除：Accept-Encoding（curl 默认
  不发，Bun fetch 发 gzip/deflate/br/zstd 类）、Connection、
  HTTP/2 伪头顺序与大小写、TLS 指纹。网关若按这些识别，
  需换真实 fetch 运行时，属架构差距。
- content-encoding 压缩（zstd/gzip 设置）未实现。
- OpenAI organization/project 头、Cloudflare gateway 头等
  provider 专属头未审计（非 free 路径）。
