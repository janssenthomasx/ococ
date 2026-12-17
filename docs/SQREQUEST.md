# sqrequest 集成：去 Bun/JS 清单与验收（0.1.13）

方向见仓库根 `AGENTS.md`（用户 2026-12-17）：0.1.13 完全去除
Bun，系统不用安装 Bun/Node；工具调用用 OCaml；sqrequest 是
独立程序（SA，bear ocaml-sci），复刻 Bun TLS/HTTP 请求形状
（指纹实测见 gap29-ocamlfetch 的 docs/OCAML-FETCH.md）。
红线：总 RSS <1G、低配、glibc 2.31。

## Bun/JS 依赖点盘点（2026-12-17，main e580ab8）

| # | 依赖点 | 位置 | 现状 | OCaml 替代 | 顺序 |
|---|---|---|---|---|---|
| 1 | provider fetch（free 网关判 Bun 指纹） | `lib/provider_transport.ml` fetch_host_script + `lib/bun_path.ml` | 每请求 spawn bun（bunhost 分支已做常驻池化） | **sqrequest**（本线接口层已接） | 1 |
| 2 | Responses WebSocket host | `lib/responses_ws.ml` spawn_host | **已落地**：sqrequest `--ws` OCaml WS 客户端（masked 帧/分片重组/ping-pong，wss 走 Sq_tls），NDJSON 契约不变，无 sqrequest 时 HTTP fallback | — | 2 |
| 3 | server plugin JS host | `lib/plugin_js.ml`（4310 行，host_script 内嵌 JS） | bun/node 子进程跑用户 JS/TS 插件 | **已落地（sqplugin）**：OCaml 插件独立进程 + 同一 NDJSON RPC（lib/plugin_ocaml.ml/plugin_sdk.ml，docs/PLUGIN-OCAML.md）；JS 入口默认明确迁移错误、不 spawn bun/node，OPENCODE_PLUGIN_RUNTIME=legacy 为过渡逃生口 | 3 |
| 4 | TUI plugin JS host | `lib/tui_plugin_js.ml` find_runtime | bun/node 子进程 | **已落地（sqplugin）**：同 3，TUI OCaml 进程 + 现有 ready/dispatch/slot_render/cleanup 协议 | 3 |
| 5 | codemode JS 执行 | `lib/codemode_exec.ml` spawn bun/node `-e` host_script | **已落地**：`lib/codemode_ocaml.ml` 进程内 OCaml 求值器（let..in/tools.path 输入/search/inputs/all 并行），execute 描述改 OCaml；JS host 懒启动仅兼容存量 JS 程序（OPENCODE_CODEMODE=js 可强制），建 host 不需要 bun | — | 4 |
| 6 | deps 检查把 bun 列为依赖 | `lib/deps.ml` js_host_missing、安装提示 | 缺 bun/node 提示安装 | 0.1.13 删 bun 依赖项与提示 | 5（随 1-5 落地） |
| 7 | upgrade/install method 含 bun/npm 等 | `lib/cli.ml` --method 枚举、stats_debug 包管理命令 | 原版语义面（用户选 bun 装 opencode 本身） | 保留枚举语义（1:1），但默认路径不依赖；不属运行时依赖 | 不动 |
| 8 | 系统 curl 子进程（非 JS，但同类外部运行时） | provider_transport curl 引擎、mcp_remote、oauth_exec、credential_chain、machine、server_gap、tool_web、catalog_fetch | 多处 spawn curl | sqrequest 通用 HTTP 模式逐步收编（先 provider，再 MCP/oauth 等小请求）；curl 保留为最后回退直至 sqrequest 全覆盖 | 6 |

非依赖：MCP stdio server、LSP、formatter 等用户配置的外部
命令（可能恰好是 node 程序）是用户自己的工具，不在本清单；
cli.ml 里 `/$bunfs/` 等是原版错误文案复刻字符串，不是运行时。

## transport 接口层（本线已落地）

- `lib/sqrequest.ml`：引擎解析 + 帧 codec。
  `OPENCODE_TRANSPORT=auto|sqrequest|bun|curl`，默认 auto：
  sqrequest（`$OPENCODE_SQREQUEST` → exe 同目录 → PATH）→
  Bun → curl。无 sqrequest 二进制时行为与之前完全一致。
- `Provider_transport.send_stream`：sqrequest 以
  `--curl-compat` one-shot 模式 spawn（meta 行+body 入、
  curl -i 形状出，与 Bun fetch host 同契约），响应状态机/
  超时/错误分类三引擎共享。auto 下 sqrequest 在首 chunk
  前失败（spawn 失败/fetch 错误/预 head 死亡）透明回退
  Bun→curl 一次；已交付 chunk 后绝不重放。
  `OPENCODE_TRANSPORT=sqrequest` 禁回退、缺失即大声失败，
  供验收证明没偷用 Bun。0.1.13 移除回退与 Bun 引擎。
- 常驻 host 帧协议与 gap29-bunhost 对齐（meta 行
  id/url/method/headers/body_len + 原始 body；cancel 帧；
  head/chunk(len 前缀)/end/error JSON 行），codec 已在
  `Sqrequest.request_frame/cancel_frame/parse_response_frame`，
  bunhost 的 demux/背压（8 并发、per-request 4MB 队列）/
  预 head 回退语义可原样复用到 sqrequest host 模式，
  RSS 有界。
- 密钥不进 argv（meta 经 stdin），与 Bun/curl 路径一致。

## 0.1.13 去 Bun 验收标准

环境：PATH 无 bun/node、~/.bun 不存在（或改名隔离）、
`OPENCODE_TRANSPORT=sqrequest`（禁回退）。

1. iceman free 模型真实推理成功（never big-pickle），
   流式输出完整；title/compaction 等伴随请求同样走
   sqrequest。
2. 工具调用全通：bash/read/edit/grep 等内置工具、subagent、
   codemode OCaml 路径、MCP（stdio+remote）。
3. 插件：OCaml 插件加载/hook/tool 全通；JS 插件给出明确
   迁移错误，不静默失败、不尝试 spawn bun/node。
4. `deps`/doctor 不再报告 bun 缺失；启动与 --help 不触碰
   bun_path。
5. RSS：长会话 + 并发 subagent 实测总 RSS <1G（目标远低）；
   sqrequest host 常驻 RSS 单独计量。
6. glibc 2.31 机器（或符号校验 + InstaBox）可运行；
   release 包内含 sqrequest 二进制，exe 同目录发现生效。
7. 全量 runtest 在 GitHub Actions 过；本机只跑相关测试。
8. 代码面：`grep -rn Bun_path lib/` 只剩历史注释，
   fetch_host_script/host_script 内嵌 JS 删除。
