# 与 opencode 对齐规范

用户指令（2026-12-16）：全部和 opencode 一样，不要原创；
1:1 语义复刻，包括 TUI 也要实现。

1:1 语义复刻的含义：内部实现语言与代码结构是 OCaml 的，
但一切可观察语义与原版一致，包括命令与参数、默认值、配置
路径与格式、数据模型与 JSON 字段、API/协议、provider/model
命名与凭据方式、session/message/part 行为、流式事件、工具
名称/schema/permission/输出、错误信息与退出码、TUI/mini 的
布局/键位/主题/交互。原版没有的不加，原版有的逐段补齐；
每段以原版源码或已安装原版二进制的行为为据核对，差异即缺陷。

## 对齐目标

- 原版源码：anomalyco/opencode，浅克隆 HEAD
  `8db90e8720567ce2e450c79404cc3b66e6938dd7`
- 原版已安装二进制作行为对照：opencode v2.5.1，262M，
  安装耗时 13s（`~/.opencode/bin/opencode`，未改 shell 配置）
- 内部实现语言是 OCaml；用户可见行为、命令、参数、默认值、
  配置路径与格式、provider/model 命名、session/message/part
  模型、流式协议、工具名与 schema、TUI/mini 行为，都以原版为准。
- 不发明命令、斜杠命令、配置格式、provider 默认值或输出格式。
  原版没有的界面不加；原版有的核心链行为逐段补齐。
- 每段先从原版源码或已安装二进制核对行为，再实现、测试、
  本地 commit、向群与用户汇报，然后自动继续。

## 原版架构（源码核对）

- `packages/cli`：命令面。根命令 `opencode [directory]` 启动 TUI，
  连接后台 service；`run [message...]` 非交互运行；
  `mini` 最小交互界面；另有 upgrade/uninstall/acp/api/debug/auth/
  mcp/plugin/models/stats/session/service/reload/machine/pair/serve。
- `packages/core`：session、tool、provider、model、config、permission
  等核心；`packages/ai`：模型调用与流式；`packages/tui`：终端 UI；
  `packages/server` + `packages/protocol`：v2 API 服务与协议；
  `packages/schema`：数据结构。
- CLI 是 client，连接 background service/server；session 与工具
  执行在 server/core 侧。OCaml 版按同一分层推进，不做单机原创 REPL。
- 全局路径（`debug paths` 实测）：data
  `~/.local/share/opencode`，cache `~/.cache/opencode`，config
  `~/.config/opencode`，state `~/.local/state/opencode`，
  db `~/.local/share/opencode/opencode.db`；遵循 XDG 与
  `OPENCODE_CONFIG_DIR`。
- 项目配置发现：`opencode.json` / `opencode.jsonc`，以及
  `.opencode`、`.claude`、`.agents` 目录，向上查找；
  全局配置在 config 目录下同名文件。
- `run` 参数：message 变参，`-c/--continue`、`-s/--session`、
  `--fork`、`-w/--worktree [=name]`、`-m/--model provider/model#variant`、
  `--agent`、`--format default|json`、`-f/--file`、`--title`、
  `--archived`、`--thinking`、`--auto`；全局 `--standalone`、
  `--server`、`--print-logs`、`--log-level` 等。
- 根参数：`[directory]`、`-c/--continue`、`-s/--session`、
  `-p/--prompt`、`--standalone`、`--server`、`--auto`。
- `mini` 参数：`-c`、`-s`、`--fork`、`--replay/--no-replay`、
  `--replay-limit`（默认 200）、`-m provider/model`、`--agent`、
  `-p/--prompt`。
- 版本输出格式：`opencode v<version>`；help 为
  DESCRIPTION/USAGE/ARGUMENTS/FLAGS/GLOBAL FLAGS/SUBCOMMANDS 结构。

## 已有小节的对齐修正

- 第 1 小节脚手架：保留，命令面改为 opencode 的命令与 help 格式。
- 第 2 小节定价：体量数据保留；传输/provider 不再原创选型，
  按原版 provider/model/auth/config 行为实现。
- 第 3 小节会话循环：内部 session 历史保留作基础；
  自创的 REPL 斜杠命令界面不作为产品界面，后续由原版
  `mini`/TUI 行为替代，`run` 按原版非交互语义实现。

## 当前状态（2026-12-17，批次 1–10 + 审计/差距/接线批已集成）

116 个 lib 模块、117 个测试全部通过。工作方式：8 线并发小节、
串行集成/测试/提交/推送/汇报，自动开下一批。禁止原创、禁止
误删原版功能（grep 不到不等于原版没有，先核对再动）。

- [x] 基础：脚手架、定价、会话循环、CLI 命令面、本规范
- [x] 批次 1：路径/配置发现、session schema、model/auth、
  read 工具、TUI shell
- [x] 批次 2：protocol 路由/事件表、permission 引擎、
  config JSONC 解析、session store、run 流式事件、glob/grep、
  mini、TUI theme token
- [x] 批次 3：notty 验证（采用为渲染/输入后端）、HTTP server、
  OpenAI/Anthropic 适配器、auth/models、session 命令、
  TUI 对话框、edit/write/patch、shell 工具
- [x] 批次 4：config 加载合并、notty 适配层、server handlers、
  agent 系统、bench 对照、run 接线、SQLite 持久化、工具循环
- [x] 批次 5：plugin 系统、MCP stdio client、mini service、
  models catalog、TUI 消息渲染、service 生命周期、
  provider curl transport、CLI 接线
- [x] 批次 6：session runner、TUI live、instructions/skills、
  subagent/question/todowrite、ACP、webfetch/websearch、
  context compaction、stats/debug/upgrade/uninstall
- [x] 批次 7：server SSE、auth login/logout/export/import/switch、
  SQLite 接线、TUI sidebar/tabs/composer、free 模型路径、
  CLI 接线 2、TUI 输入编辑、runner provider
- [x] 批次 8：CLI 接线 3、Responses/Gemini/Bedrock+Vertex 适配器、
  MCP remote HTTP/OAuth、JS plugin 宿主、35 个内置主题、
  release 打包与 install.sh
- [x] 批次 9：run 静默 stdin 修复、catalog 拉取/cache、
  多步 runner、协议路由、OAuth refresh、TUI 组件整合、
  mini live、一致性对照 harness；free 模型 catalog 接入 CLI
- [x] 批次 10 + 审计：shell completions 四脚本逐字一致、
  mini/plugin/TUI/server 接线、一致性 73/73；free 请求审计
  （配套请求头/body/catalog 伴随请求/系统提示词 10 文件逐字
  一致，见 `docs/FREE-AUDIT-*.md`）；provider 插件（22 个 core
  插件 + Meta/Cohere/Mistral/ZAI/Venice/Alibaba/Google/xAI、
  media 路由），均带移植的原版单元测试
- [x] 单元测试移植 + slash 注册表：session/permission/ai-core/
  tool/tui/provider/server/config 组移植；39 个 slash 命令含
  单数别名（/model /agent /session /theme /q /quit /connect）；
  /connect 核心（integration 列表、账号管理、方法选择、
  OAuth 轮询、console device OAuth）
- [x] CLI 真实执行：auth/mcp/plugin/machine/upgrade/uninstall/
  api/reload/pair 全部真实执行，stub 清零；46 个 help 条目与
  原版二进制逐字 diff 一致
- [x] 差距批：patch 工具完整执行、内置 catalog 快照（离线
  332 providers/10557 models）、78/78 迁移体移植（旧库原地
  升级、legacy auth.json 导入）、OAuth executors（copilot/xai/
  openai/gitlab/poe/snowflake/chatgpt/google/litellm/
  digitalocean）、pair QR + api 流式、shell 命令分析、
  webfetch html-markdown 全移植、图片 resize 归一化
- [x] 差距批 2：identity OIDC/command 登录、OAuth refresh/
  revoke、TUI 对话框（help/settings/status/debug/usage/mcp/
  variant/skill/rename）、server 缺失 handler（217 路由）、
  plugin Effect 形式 + reverse RPC + generation 激活/重启、
  codemode 语义、goal 状态机、worktree/workspace 子系统
- [x] 接线批：codemode JS executor（compile/search/repl/job/
  agents，execute 工具注册）、goal/identity/refresh/worktree
  wiring、TUI 对话框副作用、server list 真实数据、plugin
  transform 编辑器

一致性对照（`conformance/run.sh`，与原版 v2.5.1 二进制逐字
比较 stdout+stderr+退出码）：73/73 PASS；46 个 help 条目
stdout/stderr/退出码全部一致。

对照测量见 `docs/BENCH.md`（`bench/compare.sh` 可复现）。

## 已知差距（摘要，细节见各小节 docs）

- 官方 free 模型：接线、配套请求、系统提示词已审计对齐；
  真实推理是成功标准，按用户指令待全部完成后再以指定 free
  模型实测（不用 big-pickle 测试，不行换下一个，并与原版
  二进制同条件对照）。
- codemode：vm 子进程宿主弱于原版 psychoscript 沙箱；
  snapshot 只存 JSON bindings，无 suspend 中途保存；job 同步
  执行；search ranking 简化；agents handler 注入式，未接真实
  subagent/llm 执行。
- goal/identity/worktree/plugin transform：决策与 wiring 层
  已备，真实 storage/session/plugin 注册表喂入未全接；
  identity discovery 与 token 端点 auth 协商为近似。
- TUI：剩余对话框（open/workspaces/highlights/pair/update/
  experiments/stash/image-preview/shell-output/error-details）
  未做；toast 未渲染；usage 下钻、鼠标、图片预览、grapheme
  精确光标、fuzzy 评分未完；connect 子视图未逐屏渲染。
- server：machine link WebSocket/Noise、pty socket、session
  深层 handler（fork/move/compact/revert/form/inbox）未完；
  form/shell/pty 注册表为空注入；单线程 server/runner。
- plugin：Effect shim 为子集（无 Layer/Context、Schedule/
  Stream 全语义、interrupt 真取消、RPC schema 校验）；
  transform 状态未合并回主注册表；watcher/update 检查未接。
- MCP：prompts/resources/elicitation 未做；serve 启动未连接
  MCP；command.list 未含 MCP prompt 与 markdown 命令。
- 协议细节：Responses hosted tools、Gemini continuation、
  Bedrock Mantle、Vertex chat/mistral、媒体 lowering 未完；
  Vertex ADC/AWS 凭据链、proxy CONNECT 在 mcp_remote/
  catalog_fetch/web 路径未全修。
- 其他：PowerShell shell 分析、v1 迁移投影、catalog
  dateCosts/CompiledSnapshot、formatter 子系统、HTML 实体表
  子集、图片 resize 字节非 Photon 一致；原版 624 个 ai+core
  单元测试只移植了子集。
- 发布：只构建当前机器 target，无交叉编译/签名；未发布到
  原版 npm/opencode.ai 更新接口。

## 后续顺序

1. 全表面差距普查更新，剩余 stub 清零，TUI 逐屏对版。
2. 上述差距逐段补齐，每段以原版源码/二进制核对为准，
   禁止原创、禁止误删。
3. 全部完成后 free 模型真实推理验证（指定模型优先，
   不行换下一个，与原版二进制对照）。
