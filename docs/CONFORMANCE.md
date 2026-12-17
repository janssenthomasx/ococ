# 与原版二进制一致性对照

对照对象：原版 `~/.opencode/bin/opencode` v2.5.1 与 OCaml 版
`_build/default/bin/main.exe`（本 worktree HEAD `30dfb5c` 构建）。
只跑无副作用命令：`--help`/`--version`/`debug paths`/未知 flag 与
未知子命令/`--completions`，不启动 TUI、不登录、不编译/运行原版源码。

复现：`sh conformance/run.sh`（可传 ours/original 路径覆盖默认值）。
每例比较 stdout、stderr、退出码三者逐字一致才算 PASS；
单例超时 10 秒（`CONFORMANCE_TIMEOUT` 可调）。

## 结果（2026-12-16）

73 例：**46 PASS / 27 FAIL**。

### 一致（46）

- 根：`--help`、`-h`、`--version`、`-v`、未知 flag、未知命令、
  `--log-level bogus --help` 错误形状
- 顶层 help：acp、debug、auth、mcp、plugin、models、stats、mini、
  run、session、service、serve
- 嵌套 help：debug agents/config/heap-dump/paths、auth list、
  mcp list/add、plugin list、session list/delete/export/import、
  service start/restart/status/stop/get/set/unset
- `debug paths`、`debug paths config`、`debug paths data`、
  `debug paths <badname>` 错误形状
- 未知 flag 错误形状：run、mini、serve、models

### 差异（27）

1. **shell completions 未实现（1）**
   `--completions bash`：原版输出 1432 行补全脚本，OCaml 版无输出
   （退出码同为 0）。

2. **顶层 help 缺失，回落根 help（7）**
   upgrade、update、uninstall、api、reload、machine、pair 的
   `--help` 打印根 help 而非各自 help（退出码同为 0）。
   例：原版 `opencode upgrade [flags] [<target>]` +
   `--method, -m choice`，OCaml 版是根 DESCRIPTION/USAGE。

3. **嵌套 help 未实现，报错退出（11）**
   auth login/logout/export/import/switch、mcp auth/logout、
   plugin add/check/update/remove 的 `--help`：原版打印各自 help
   退出 0；OCaml 版打印父命令 help，stderr 报错，退出 1。

4. **machine 嵌套 help 回落根 help（4）**
   machine add/list/remove/update 的 `--help` 打印根 help
   （退出码同为 0），与第 2 类同因：machine 命令族未接线。

5. **未知子命令 + `--help` 语义不同（3）**
   `session|auth|debug definitelynotacommand --help`：原版
   `--help` 胜出，打印父 help 退出 0；OCaml 版 stderr 报错退出 1。
   附带发现 OCaml 版内部错误文案不一致：auth/session 用
   `No command named "x" in opencode auth`，debug/mcp/plugin 用
   `Unknown subcommand "x" for "opencode debug"`。

6. **upgrade 未知 flag 错误形状（1）**
   `upgrade --badflag`：退出码同为 1，但原版 help 正文是 upgrade
   自己的、stderr 为
   `Unrecognized flag: --badflag in command opencode upgrade`；
   OCaml 版是根 help + `... in command opencode`。属第 2 类的延伸。

## 修复顺序建议（cli 接线小节）

1. 补齐第 2/3/4 类 help 文本与命令分发（共 22 例），文案以原版
   `--help` 输出为准逐字转录。
2. 未知子命令时 `--help` 胜出（第 5 类），并统一错误文案。
3. `--completions` 生成脚本（第 1 类）：原版为静态生成脚本，
   需按命令树生成 bash/zsh/fish/powershell/sh/pwsh 六种。


## Census6 复跑（2026-12-17，批23 HEAD，内部版本 0.1.7）

- 首跑 334 pass / 127 fail 无效：/tmp 100% 满，harness 的
  mktemp 工作目录写失败（原版超时、我方 exit 2）；且根 help
  按用户要求带内部版本后缀，与原版差一行（已逐字核对仅此一行）。
- 复跑：TMPDIR 指 worktree 本地，wrapper 仅剥离根 help 的
  `(opencode-fast 0.1.x)` 后缀，其余 stdout/stderr/exit 逐字比：
  **451 pass / 10 fail**（共 461 例）。
- 10 例失败均为原版侧当前机器状态挂起：auth login/session
  delete/session export/auth export/mcp auth 未知目标、
  run --agent 未知、machine update x2、api header/shape。
  手工复核原版超时 exit 124（连 service 挂起），我方立即以
  预期文案 exit 1；run-agent-unknown 复核一致。未发现新的
  逐字差异；空闲时复跑取干净的 461 数字。
