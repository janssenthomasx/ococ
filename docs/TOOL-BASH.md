# shell 工具对齐记录

原版工具名是 `shell`（插件 id `opencode.tool.shell`），`bash` 是
旧 permission 名，迁移时改名为 `shell`。本小节按原版实现，
文件 `lib/tool_bash.ml`。

## 原版证据

- `packages/core/src/tool/plugin/shell.ts`：name/id、描述文案、
  输入 schema（command 必填；workdir/timeout/background 可选；
  timeout 非负整数毫秒，默认 120000、上限 600000，前台超时
  转后台，background 时 timeout 停命令）、结构化输出
  （shellID/exitCode/signal/killed/truncated/fullOutputPath/pid/
  wallTimeSeconds/output，stdout+stderr 合并）、background
  参数与通知文案、workdir 不存在/不是目录的错误文案、
  环境变量 AGENT=1、OPENCODE=1、AI_AGENT 缺省 opencode、
  OPENCODE_SESSION_ID。
- `packages/core/src/shell/result.ts`：无输出文案
  `(no output, exit code 0)` / `(no output)`、失败通知
  `Exit code: N`、信号 128+信号号、超时通知文案。
- `packages/core/src/shell/permissions.ts` + `parse.ts`：
  先 external_directory，再 action=shell，resources 为扫描出的
  子命令，save 为命令头加通配；不可分析命令时 resources 为
  整条命令且不保存。
- `packages/core/src/shell/select.ts`：Linux 选 $SHELL（兼容
  名单 bash/dash/ksh/sh/zsh/powershell/pwsh，fish 不兼容），
  否则 bash、zsh、sh；zsh 参数 `+o nomatch -c`，powershell
  `-NoLogo -NoProfile -NonInteractive -Command`，其余 `-c`。
- `packages/core/src/tool-output.ts` + `shell.ts` keepEnds：
  上限 2000 行 / 50 KiB，超限保留头尾各半，中间插入
  `[lines a-b of N cut (size); full output saved to file]`
  （切在行中间时 `part of` 前缀），fullOutputPath 指向完整输出。

## 本小节实现

- permission_requests（external_directory 优先、子命令拆分、
  save 模式）、execute（authorize 回调按序审批、workdir 校验、
  环境变量、合并输出到文件、前台等待、超时转后台返回
  Running + shellID/pid/fullOutputPath、background 立即返回）、
  truncate_output、notice/to_model_content、shell 选择与参数。

## 遗留差距

- 子命令扫描是简化版（引号感知地按 ; && || | 换行拆分），
  原版是完整 portable shell scanner（shell/scan.ts，含重定向、
  命令替换、cd 目录收集、不可分析判定与 UnverifiableError）。
- 未接 session/job/通知链：后台完成通知、wait/cancel 工具、
  中断语义、持久 shell、Code Mode 变体未做；background 的
  timeout 停命令未实现（无守护进程计时）。
- 输出文件在临时目录，未按原版 cache/shell 路径与保留清理；
  截断的 UTF-8 边界与行切分是近似实现。
- 未接 Permission 服务与 session/run 调用链，拒绝文案由
  authorize 回调提供。
