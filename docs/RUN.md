# run 命令接线对齐核对

1:1 语义复刻 opencode。证据来自原版源码纯文本（HEAD 8db90e87）：
`packages/cli/src/commands/commands.ts` 的 run spec、
`packages/cli/src/run/run.ts`、`run/noninteractive.ts`、`run/ui.ts`、
`packages/cli/src/session-target.ts`。未编译/运行原版源码。

## 已实现（lib/run_cmd.ml）

- 参数解析：message 变参；-c/--continue、-s/--session、--fork、
  -w/--worktree[=name]（optionalValue：裸 flag 不吞下一个参数，
  空值等同未命名）、-m/--model provider/model#variant、--agent、
  --format default|json（默认 default）、-f/--file 可重复至多 100、
  --title、--archived、--thinking、--auto 及隐藏别名 --yolo /
  --dangerously-skip-permissions；全局 --standalone/--server 等透传。
  支持 --flag=value 与短 flag 内联值，-- 后全部作 message。
- 校验顺序与文案同 run.ts：--fork requires --continue or --session；
  --worktree starts a new session and cannot be combined with
  --continue or --session；合并后 message 为空报
  You must provide a message。mergeInput：参数在前，管道 stdin 追加。
- 文件附件同 prepareFile：不存在报 File not found: <input>；目录/
  特殊文件/超过 10 MiB 报 Cannot attach a directory, special file,
  or file larger than 10 MiB: <input>；文本文件以
  <file name="..."> 包裹进 prompt，图片/PDF 以 data: URI 附件传递。
- session 目标同 session-target.ts：-s 命中则 resume，未命中以该 id
  新建，--fork 未命中报 Session not found；-c 取最新 root session，
  无则新建；fork 复制历史到新 session。--title 只作用于新建
  session，空 title 取 message 前 50 字符（超长加 ...）；
  --archived 只作用于新建或 fork，且在首个 prompt 前。
- 一轮流式输出经注入的 transport（mock 验证）：事件折叠复用
  lib/turn.ml，用户/assistant/idle 消息落 session store。
- default 格式同 noninteractive renderer + ui.ts：step 头
  > agent · model 走 stderr 块；text 非 TTY 打 stdout、TTY 走
  stderr 块；reasoning 仅 --thinking 时显示且带 Thinking: 前缀；
  工具完成/失败行走 stderr，失败带 ✗ 与 Error: 行。
- json 格式：每行 {type,timestamp,sessionID,part}，type 为
  step_start/text/reasoning/tool_use/step_finish；part 形状同
  noninteractive.ts（含 reasoning metadata、tool state、step-finish
  的 reason/cost/tokens）。错误行 {type:"error",timestamp,sessionID,
  error:{type:"unknown",message}}，未知 session 时 sessionID 为 ""。
- 退出码：成功 0；校验/文件/model/transport/无 finish/finish error
  均为 1。无 finish 文案 The stream ended without a finish event.；
  model 解析错误文案 Invalid model reference: <input>。

## 差距

- cli.ml 尚未接线（本节不改 cli.ml）：run 仍走旧 Repl 路径；
  合并时把 run_command 改为 Run_cmd.parse + execute，并注入真实
  transport（server client / provider 适配），help 显示仍归 cli.ml。
- transport 为注入式 mock 接口；真实 server 事件流
  （session.step.started 等）、permission 自动拒绝/--auto 批准、
  question 取消、background jobs 等待、retry 事件、SIGINT 取消、
  reconcile 补打尚未接。
- --worktree 只做参数与互斥语义，未真正创建 git worktree location。
- 工具行只实现 toolInlineInfo 的 fallback 形状与 shell 块；
  各工具专属 icon/title/body 待 mini tool 小节。
- Session store 无 location/archived 字段：-c 未按 directory 过滤，
  archived 只记录在 outcome 未落库；title 的 50 字符按字节截断，
  原版按 JS 字符串长度。
- 未知 flag / 缺值 / format 非法值的报错文案是本模块的，
  原版 Effect CLI 的确切文案待 cli 接线时核对（原版未知 flag
  显示 help 并 exit 1）。
- test/test_run_cmd.ml 未接入 test/dune（本节不改该文件），
  合并时需把 test_run_cmd 加进 tests 名单。
