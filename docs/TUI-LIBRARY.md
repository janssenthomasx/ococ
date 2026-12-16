# OCaml TUI 第三方库评估

用户指令：界面不是做新的，要和 opencode 一样，1:1 语义复刻；
第三方 OCaml TUI 库评估后可以引入。库只能做终端渲染/输入引擎，
布局、键位、主题、文案、交互语义仍以原版 opencode TUI 为准。

## 候选

- notty 0.2.3（2022）：声明式终端图像与输入解码，核心无 IO，
  notty-unix 后端。稳定但更新慢。适合做渲染后端：我们自己的
  布局函数产出 cell 图像，notty 负责 diff 与输出。
- nottui + lwd 0.5（2026）：notty 之上的响应式 widget 工具包，
  有 layout 与事件分发，nottui-unix/nottui-lwt 后端，无 Eio 后端。
  社区小。widget 语义与原版 OpenTUI 不同，引入会把布局模型
  绑到它的 widget 树上，1:1 对齐成本高。
- lambda-term 3.4.1：utop 在用的行编辑与旧 widget 集，Lwt 依赖。
  行编辑成熟，但全屏 TUI 不是它的强项，引入 Lwt 会影响整个
  运行时选型。
- minttea 0.0.2（2023）：BubbleTea 风格，Riot 运行时，基本停更。
  不引入。

## 结论

- 首选评估 notty + notty-unix 作为渲染/输入后端，保留我们自己
  的纯渲染与 step 函数（已按原版布局实现），只替换终端输出层：
  alt screen、resize、键位解码、truecolor、鼠标。
- 引入前做小节验证：opam 安装耗时与依赖体积、冷编译时间、
  产物大小增量、与现有纯渲染输出逐行 diff 一致、键位事件
  覆盖原版 keybind（ctrl+x leader、shift+tab、ctrl+p 等）。
- 若 notty 的输入解码覆盖不了原版键位语义，则维持自研终端层，
  不为用库而改变界面语义。
