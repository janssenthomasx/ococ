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

## 后续小节顺序（对齐版）

1. CLI 命令面与 help/version 与原版一致（本小节）。
2. 全局路径与配置发现（XDG、OPENCODE_CONFIG_DIR、
   opencode.json/jsonc、.opencode 目录）。
3. service/server 协议与 session/message/part 存储模型。
4. auth/provider/model：`auth list/login`、`models`、
   model 格式 provider/model#variant、原版凭据与环境变量。
5. `run` 一轮流式对话：原版输出格式（default/json）、
   thinking、file、title、continue/session/fork 语义。
6. 只读工具：原版工具名、schema、permission 语义。
7. `mini` 最小交互界面，再到 TUI。
8. 对照测量：启动、RSS、冷编译、产物大小（原版二进制 262M）。
