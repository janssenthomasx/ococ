# 核心链与 TUI 定价（第 2 小节）

日期：2026-12-16
原版源码：anomalyco/opencode 浅克隆（depth 1），HEAD
`8db90e8720567ce2e450c79404cc3b66e6938dd7`，438M、17555 个文件，
克隆耗时 392s。只读源码，不编译原版。

## 原版体量（TypeScript/TSX 行数，含测试）

| 包 | 文件 | 行数 | 与核心链关系 |
| --- | ---: | ---: | --- |
| packages/core | 1159 | 340563 | session/tool/provider/model 等核心 |
| packages/tui | 586 | 132926 | 终端 UI |
| packages/ai | 660 | 114693 | 模型调用、流式、工具协议 |
| packages/cli | 220 | 30106 | CLI 入口与命令 |
| packages/server | 156 | 26120 | 服务端 |
| packages/schema | 142 | 10824 | 数据结构 |
| packages/protocol | 63 | 6706 | 协议 |

核心链关键文件示例：`cli/src/index.ts` 200 行、
`cli/src/run/run.ts` 242 行、`cli/src/run/noninteractive.ts` 682 行、
`core/src/session.ts` 648 行加 `core/src/session/` 21344 行、
`core/src/tool.ts` 1011 行加 `core/src/tool/` 10254 行、
`ai/src/loop.ts` 231 行、`ai/src/text.ts` 476 行、
`tui/src/app.tsx` 1557 行加 `tui/src/component/` 19223 行。

结论：不复制整个 monorepo。OCaml 版只做核心链 MVP，
用原生单文件程序换启动速度、RSS 和产物大小优势。

## 核心链 MVP 定价

| 小节 | 内容 | 预估 OCaml 行数 | 风险/依赖 |
| --- | --- | ---: | --- |
| 3 | 会话循环：REPL、内存历史、斜杠命令、退出/中断 | 300-500 | 低，纯标准库 |
| 4 | 一轮流式对话：OpenAI 兼容接口、SSE 增量解析、错误处理 | 400-700 | 中，见传输选型 |
| 5 | 一个只读工具：读文件/列目录，限制在工作目录内，工具调用回填 | 300-500 | 中，工具协议格式需与模型约定 |
| 6 | 对照测量：启动、RSS、冷编译、产物大小，脚本与报告 | 200-400 | 低，需原版已安装二进制作对照 |
| 合计 | 核心链 MVP | 1200-2100 | 4 个小节左右 |

传输选型：OCaml 标准库没有 TLS/HTTP/JSON。第 4 小节先用
`curl` 子进程做 HTTPS+SSE 传输、自己写最小 JSON/SSE 解析，
避免一开始引入 cohttp/lwt/ssl/yojson 的安装与版本成本；
接口层隔离，后续可替换为原生库。API key 只从环境变量读，
不进仓库、不进群消息。provider/model 用环境变量配置，
默认值待用户/群里确认。

## TUI 定价

原版 TUI 约 13.3 万行。OCaml MVP 版 TUI（raw mode 输入编辑、
流式渲染、滚动、状态栏）预估 1500-3000 行、3-5 个小节，
且终端兼容性风险高，约为核心链 MVP 的 2-3 倍工作量。
建议：核心链先以 CLI REPL 交付并完成对照测量，TUI 作为
独立阶段再定价立项，不阻塞核心链。

## 已完成基线

- OCaml 4.14.1 switch 编译 389s，dune 3.25.0 安装 124s
- 冒烟 build/run 均小于 1s，冒烟 exe 1.2M
- 第 1 小节脚手架 exe 1.9M，首次 build+test 约 1.9s
