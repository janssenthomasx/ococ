# notty 引入验证

界面 1:1 和 opencode 一样，库只做渲染/输入引擎。本小节验证
notty 能否在不改变布局/键位/主题语义的前提下做终端后端。
验证程序在 `spike/notty_spike.ml`，未加入主项目 dune 依赖。

## 安装

- `opam install notty`：39s，版本 0.2.3。`notty-unix` 不是独立
  opam 包，是 notty 包内的 findlib 子库 `notty.unix`。
- 新增依赖：cppo 1.8.0、ocamlbuild 0.16.1、ocamlfind 1.9.8、
  topkg 1.1.1、uutf 1.0.4（后三者多为 uutf 的构建依赖）。
- notty 库目录 2.5M。notty 依赖 ocaml >= 4.08 且 < 5.4，
  本机 4.14.1 满足；注意 OCaml 5.4+ 时需复查。

## 渲染逐行 diff

把现有 `Tui.render_lines ~color:false` 的每一行做成
`Notty.I.string A.empty`，`I.vcat` 后用 `Render.to_buffer`
（Cap.dumb）渲染，与原行逐行比较（去尾空格）：

- home 80x24：24 行一致
- home 窄屏 40x20：20 行一致
- session 消息区 80x24：24 行一致
- ANSI Cap 下 truecolor（rgb_888）+ bold 正常输出转义序列，
  主题色值可直接映射到 `A.fg (A.rgb_888 ...)`。

## 键位解码覆盖

`Notty.Unescape` 解码实测：

| 输入 | 解码 | 原版用途 |
|---|---|---|
| ctrl+x | ASCII X + ctrl | leader |
| ctrl+p | ASCII P + ctrl | command palette |
| ctrl+c / ctrl+d | ASCII C/D + ctrl | app.exit |
| shift+tab | Tab + shift | agent.cycle |
| esc | Escape | 中断/退出 shell |
| 方向键 | Arrow up/down/left/right | 历史/光标 |
| tab / backspace | Tab / Backspace | 补全/删除 |
| UTF-8 中文 | Uchar 逐字 | 输入 |
| enter（CR） | ASCII M + ctrl | input.submit |
| ctrl+j（LF） | Enter | input.newline |

注意适配层映射：notty 把 CR 报为 ctrl+M、LF 报为 Enter，
与原版 return 提交、ctrl+j 换行的语义对应时需在适配层
把 ctrl+M 归一为 Enter、Enter 归一为 ctrl+j。shift+return
在多数终端与 return 不可区分，原版同样受终端协议限制。
`Notty_unix.Term` 提供 alternate screen、隐藏光标、鼠标与
bracketed paste 开关、SIGWINCH resize 事件与 winsize，
覆盖现有自研终端层的功能面。

## 编译与体积

- 冷编译：主程序 `bin/main.exe` 19.1s，spike（主 lib + notty）
  9.2s。两次测量受并发任务影响，量级相同，notty 不显著
  增加冷编译。
- 产物：main.exe 3,039,920 字节，spike 3,507,704 字节，
  增量约 0.45M（spike 还含验证代码本身）。

## 结论：引入

引入 notty + notty.unix 作为渲染/输入后端，理由：渲染逐行
一致、键位全覆盖、truecolor 与 resize/鼠标/paste 齐备、
体积增量小、核心无 IO 易测。引入方式：保留 `lib/tui.ml`
纯渲染与 step 语义，新增适配层把渲染行/主题色转 notty
image、把 notty 事件转现有 key 类型（含 CR/LF 归一）。
主项目 dune 依赖与 opam 依赖声明由主 agent 集成时添加。
