# Mini 对齐记录

用户指令（2026-12-16）：1:1 语义复刻 opencode，不要原创。
本文记录原版 mini 核对结果与 OCaml 版小节实现。原版源码只读
纯文本，对齐目标 opencode v2.5.1 / 源码 HEAD 8db90e87。

## 原版结构

- 命令：`opencode mini`，参数 `-c/--continue`、`-s/--session`、
  `--fork`、`--replay/--no-replay`、`--replay-limit`（默认 200）、
  `-m/--model provider/model`、`--agent`、`-p/--prompt`
  （`packages/cli/src/commands/commands.ts`）。
- handler（`packages/cli/src/commands/handlers/mini.ts`）：
  先 `validateMiniTerminal`，连接 background service，
  `replay = flag ?? config.mini.replay ?? true`，
  `replayLimit = flag ?? config.mini.replay_limit`，
  传 home/state/log 路径与 TUI config。
- 入口（`packages/cli/src/mini.ts`）：
  - stdout 非 TTY 直接失败：`opencode mini requires a TTY stdout`，
    红色加粗 `Error: ` 前缀，退出码 1。
  - stdin 非 TTY 时先读完管道输入，再打开 `/dev/tty`
    （Windows `CONIN$`）作交互输入；打不开失败：
    `opencode mini requires a controlling terminal for input`。
  - 初始输入 `mergeInput(piped, prompt)`：管道在前、
    `--prompt` 在后，中间一个换行；空管道视为无。
  - 校验：`--replay-limit` 必须正整数，否则
    `--replay-limit must be a positive integer`；
    `--fork` 无 `--continue/--session` 时
    `--fork requires --continue or --session`；
    model 解析失败 `--model must use the format provider/model[#variant]`
    （mini 的 model 也接受 `#variant`）。
  - session 目标解析：continue/session/fork/model/agent，
    `Session not found` 作为输入错误报出。
- 前端（`packages/tui/src/mini/`，约 1.9 万行）：split-footer
  架构。scrollback 不可变、只追加，成为终端历史；footer 是
  唯一可重绘区（prompt、statusline、permission、form、菜单）。
  不用 alternate screen。
- 入口 splash（`splash.ts`）：scrollback 首行前空一行，
  `▪ oc mini v<version> · <directory>`（mono 为 `[O] oc mini`，
  分隔符 ` - `），宽度不够时依次丢弃完整路径、只留末段、
  丢路径、丢版本。退出 splash：logo 右半 + `Session  <title>`
  （标题回退首条 prompt、再回退 `Untitled session`，截断 50）
  + `Continue opencode mini -s <session-id>`；窄屏只剩命令。
- scrollback 条目（`entry.body.ts`）：user 为 `› text`
  （mono `> text`），assistant 为 markdown 原文，reasoning 带
  `Thinking:` 标记并去掉 `[REDACTED]`，system trim，tool 有
  专门卡片渲染，error 加粗。user/assistant/tool/reasoning
  条目之间有空行语义（entryFlags）。
- prompt（`footer.prompt.tsx`）：左框线 `┃`（mono `|`），
  paddingLeft 1、paddingRight 2，textarea 1–6 行，
  高度足够时上下各 1 行 padding
  （`footerPromptLayout`：height >= 6+8+4 时 padding 1）。
  占位符：首轮 `Ask anything, / for commands, @ for context…`
  （mono `...`），非首轮为空；shell 模式
  `Run a command… "git status"`。
- statusline（`footer.view.tsx` + `footer.width.ts`）：组顺序
  spinner、status、esc、queued、subagents、agent、model
  （`name [variant]`）、context、provider、cost、`ctrl+p menu`，
  分隔符 ` · `（mono ` - `）；宽度不够时低优先级组依次不出现。
  状态文案：运行中 `esc stop`，shell `Shell`，两段确认时
  `Press ctrl+c again to exit` / `Press esc again to interrupt`
  （窄屏逐级缩短）。
- 键位（`config/keybind.ts` + mini 图层）：
  - `input.submit` return；`input.newline`
    shift+return/ctrl+return/alt+return/ctrl+j。
  - `prompt.clear` ctrl+c：先清当前草稿；无草稿时两段退出，
    5 秒内再按才退出，期间 statusline 提示。
  - `session.interrupt` escape：运行中两段中断，5 秒窗口，
    确认后 notice `interrupting`；idle 时 escape 清除
    已武装的 interrupt/exit 提示；shell 模式 escape 退回普通。
  - 空 prompt（光标在 0）输入 `!` 进 shell 模式；shell 中
    光标在 0 按 backspace 也退出 shell；shell 提交后回普通。
  - `prompt.history.previous/next` up/down：up 只在光标
    offset 0 时进历史（保存草稿），down 只在光标末尾时前进，
    越过最新恢复草稿；历史上限 200、去相邻重复、空 prompt
    不入历史（`prompt.shared.ts`）。
  - `app.clear` ctrl+l：清屏但保留终端 scrollback，重绘 footer。
  - `command.palette.show` ctrl+p；`agent.cycle` shift+tab；
    `variant.cycle` ctrl+t。
  - 内置 slash：`/editor`、`/settings`、`/new`、`/compact`、
    `/exit`、`/quit`、`/q`（及 `:q`）；exit 类直接关闭，
    `/new` 新建 session 并在 scrollback 写
    `new session <id>`，`/compact` 压缩上下文；
    空提交状态文案 `empty prompt ignored`，运行中
    `waiting for current response`；shell/new/compact/exit/
    settings 不能排队（`this prompt cannot be queued`）。
- replay：`--replay` 默认开。恢复 session 时把历史消息
  （最新 replay-limit 条，默认 200）重放进 scrollback；
  窗口 resize 后 250ms 防抖重放（先重写入口 splash）；
  本地已打印行上限 100。`--no-replay` 不重放。
  prompt 历史环始终由 session 的 user 消息构建（上限 200）。
- mini 设置默认值（`runtime.boot.ts` resolveMiniSettings）：
  thinking show、tools hide、shell_output hide、
  turn_summary show、footer show、splash show、
  work_spinner block-soft-slide、mono false。

## 本小节已实现

- `lib/mini.ml`：
  - `options` + `validate_options`（原版三条校验文案）、
    `merge_input`（管道 + prompt 合并）。
  - 纯状态与 `step`：逐字输入/光标、回车提交、ctrl+j 换行、
    退格/删除、up/down prompt 历史、shell 模式进出、
    ctrl+c 清草稿/两段退出、escape 两段中断/idle 清提示、
    ctrl+l/ctrl+p/shift+tab/ctrl+t 动作、`/exit`/`/quit`/`/q`/
    `:q`/`/new`/`/compact`/`/settings`、空提交状态文案。
  - 纯渲染 `render_lines/render`：入口 splash、scrollback
    条目（user `›` 等）、footer prompt（左框线、占位符、
    padding 规则）、statusline（组顺序与宽度丢弃）。
  - replay：创建时按 replay/replay-limit 恢复 scrollback，
    `replay_on_resize` 截断到最新 limit 条；prompt 历史环
    由 session user 消息构建。
  - 退出 splash 行（Session/Continue）。
  - `run` 终端循环骨架：stdout TTY 校验与原版错误文案、
    管道 stdin 合并初始输入、`/dev/tty` 交互输入、
    原始终端逐键读取（含方向键/shift+tab/delete）、
    scrollback 只追加 + footer 原地重绘、ctrl+l 清屏重绘、
    退出打印退出 splash。
- `test/test_mini.ml` 覆盖校验文案、merge、splash、占位符、
  statusline、提交进 scrollback、空提交、历史环、两段退出、
  shell、exit/new/compact、两段中断、replay limit/no-replay、
  退出 splash。主 agent 集成时注册到 test/dune，并把
  `mini` 命令接到 `Mini.run`（参数解析到 options）。

## 遗留差距

1. 未接 service/server：session 续接（continue/session/fork
   的目标解析、Session not found）、流式一轮、queued prompts、
   subagent tabs、permission/form footer、command palette 与
   model/agent/variant/settings 菜单、@ 自动补全（文件/agent/
   skill）、附件与图片预览、外部编辑器 `/editor`。
2. 颜色主题未上色（纯文本渲染）；spinner、context usage、
   cost、turn summary 未接数据。
3. scrollback 条目未做 markdown/diff/tool 卡片渲染与
   条目间空行；resize 仅纯函数截断，未接 SIGWINCH 与
   250ms 防抖重放；两段确认的 5 秒超时未计时（纯 step
   只武装/确认）。
4. 输入编辑只做单光标插入/删除与历史，未做选区、词移动、
   粘贴附件、autocomplete 菜单。
5. mono 仅占位符/分隔符/框线/用户标记，未做全量 ASCII 化。
