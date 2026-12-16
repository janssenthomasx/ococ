# TUI 对齐记录

用户指令（2026-12-16）：全部和 opencode 一样，不要原创；TUI 也要实现。
本文记录原版 TUI 核对结果与 OCaml 版小节拆分。原版源码只读纯文本，
对齐目标 opencode v2.5.1 / 源码 HEAD 8db90e87。

## 原版结构（packages/tui/src）

- `app.tsx`：应用外壳，路由 home / session，命令与键位注册。
- `routes/home.tsx`：无会话首页。居中 Logo，下方 prompt
  （maxWidth 75，左右 padding 宽屏 2、窄屏 <44 为 1），底部
  `home.footer` slot。占位符 normal：
  `Fix a TODO in the codebase` / `What is the tech stack of this project?` /
  `Fix broken tests`；shell：`ls -la` / `git status` / `pwd`，随机轮换。
- `routes/session/`：会话页。消息列表、sidebar、composer
  （shell/subagents/scripts tabs）、permission、form 等。
- `component/prompt/index.tsx`：prompt 输入区。左框线
  （SplitBorder，bottomLeft `╹`），paddingTop 1，textarea
  minHeight 1、maxHeight max(6, height/3)。占位符
  `Ask anything… "<example>"`，shell 模式 `Run a command… "<example>"`。
  空 prompt 输入 `!` 进入 shell 模式，esc 退出。
  提交后消息立即显示，session 创建异步完成。
- `component/prompt/metadata.tsx`：prompt 下 metadata 行
  `agent · model provider · variant`，variant 为 warning 色加粗；
  shell 模式显示 `Shell`；宽 <44 时隐藏 agent 与 provider；
  auto 模式在 agent 后显示 `auto`。
- `feature-plugins/prompt/footer.tsx`：prompt footer。
  左侧 `shift+tab agents`（agent.cycle），右侧
  `ctrl+p commands`（command.palette.show）；有会话时显示
  context usage、cost、scripts/subagents/shells 计数；
  shell 模式显示 `esc exit shell mode`（窄屏 `esc shell`）；
  宽 <44 隐藏快捷键提示。prompt 右侧显示当前目录（home 缩写，
  有分支时 `directory:branch`）。
- `component/logo.tsx` + `logo.ts`：block logo，左半 muted、
  右半 base 加粗；宽 <44 上下堆叠，宽 <22 只显示 go 右半，
  高 <12 隐藏。
- `config/keybind.ts`：leader 默认 `ctrl+x`；
  `app.exit` = `ctrl+c,ctrl+d,<leader>q`；
  `command.palette.show` = `ctrl+p`；
  `agent.cycle` = `shift+tab`；
  `input.submit` = `return`；
  `input.newline` = `shift+return,ctrl+return,alt+return,ctrl+j`；
  `session.new` = `<leader>n`，`session.list` = `<leader>l`，
  `model.list` = `<leader>m`，`agent.list` = `<leader>a`，
  `session.sidebar.toggle` = `<leader>b`，
  `app.clear` = `ctrl+l`（mini）。
  esc 在运行中武装 interrupt，再按确认（prompt/index.tsx）。
- `theme/`：主题 token（text.base/muted、background.raised、
  border、feedback warning/error 等），内置主题在
  `theme/assets/*.json`（含 opencode.json），支持 light/dark。
- `mini/`：最小交互界面，scrollback + footer prompt，
  与完整 TUI 共用 session 数据。

## 本小节（TUI 外壳）已实现

- `lib/tui.ml` 纯渲染函数 `render_lines/render`：home
  （居中 logo + prompt + footer）、会话消息区、prompt 左框线与
  `╹`、metadata 行、footer 快捷键与目录、窄屏 <44 规则、
  shell 模式占位符与 footer。
- 纯键位步进 `step`：逐字输入、回车提交进 Session 历史、
  退格、`!` 进 shell、esc 退 shell、ctrl+c/ctrl+d 退出。
- `Tui.run` 原始终端事件循环：alternate screen、逐键读取
  （含 UTF-8）、重绘、光标回 prompt 行、退出恢复终端；
  非 tty 时按行提交。窗口尺寸暂取 COLUMNS/LINES，默认 80x24。
- `test/test_tui.ml` 覆盖纯渲染与键位步进（主 agent 集成时
  注册到 test/dune）。

## 本小节（TUI 主题）已实现

- `lib/tui_theme.ml`：内置 `opencode` 主题 light/dark 已解析
  token（hue 色阶与 accent/interactive/neutral 别名、categorical、
  text/background/border/scrollbar、action/formfield 状态、
  feedback、diff、syntax、markdown、find 默认、dialog surface），
  色值逐项来自 `theme/assets/v2/opencode.json`，默认值按
  `packages/theme/src/tui/expand.ts` 与 `resolve.ts` 展开；
  默认主题 opencode、默认 mode dark（context/theme.tsx）。
- ANSI truecolor 上色函数与 `tint`、hue 步进
  increase/decrease；渲染默认上色，`~color:false` 纯文本。
- `lib/tui.ml` 接入：logo 左 muted/右 base 加粗与 shadow tint、
  prompt 边框与 decrease(raised) 背景、placeholder muted、
  metadata agent/model base、provider muted、variant warning
  加粗、footer 快捷键 base/标签 muted、消息 text.base。
- `test/test_tui_theme.ml` 覆盖 dark/light 色值、上色与关颜色
  （主 agent 集成时注册到 test/dune）。

## 遗留差距与后续 TUI 小节

1. 集成：根命令与 `mini` 接到 `Tui.run`（主 agent 做），
   `--prompt` 预填与自动提交、session 续接。
2. 主题配置读取：config theme name/mode、自定义主题文件发现
   与解析、system 主题、主题列表对话框、mode 锁定与持久化；
   其余内置主题（assets/*.json）与 opencode-classic 未移植。
3. 消息渲染：user/assistant/tool/reasoning part 的原版样式、
   markdown、diff、spinner、interrupt 提示。
4. 输入编辑：多行（shift+return/ctrl+j）、光标移动、历史、
   粘贴、autocomplete（@文件、/命令）、附件。
5. 对话框：command palette（ctrl+p）、model/agent/session
   list、theme list、help，leader 键序列。
6. sidebar、session tabs、composer tabs、permission/form。
7. 窗口尺寸 ioctl 与 SIGWINCH 重绘、鼠标、图片预览。
8. mini 界面：scrollback 语义与 footer，与完整 TUI 分开对齐。
