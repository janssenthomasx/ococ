# Plugin 系统核对记录

对齐目标：opencode v2.5.1 / 源码 HEAD `8db90e87`。原版源码只读
纯文本核对，未编译、未运行；命令面以已安装原版二进制
`opencode plugin --help` 及子命令 `--help` 为据。

## 命令面（原版二进制实测）

- `plugin list [--builtin]`：列插件，`--builtin` 含内置 server 插件
- `plugin add <package>`：安装并写入全局配置；package 为 npm
  registry 或 Git package specifier
- `plugin check [<target>]`：检查 package 插件更新
- `plugin update [<target>]`：更新 package 插件，省略 target 更新
  全部过期插件
- `plugin remove <package>`：从全局配置移除

## 配置形状

- 配置字段 `plugins`：数组，元素为字符串，或
  `{ "package": string, "options"?: { ... } }`
  （`packages/schema/src/config/plugin.ts`）。
- 字符串以 `-` 开头是 remove 操作，`-` 单独出现报错
  `Plugin remove operation requires a target`。
- `./`、`../` 相对配置文档所在目录解析；`file://` 解包为路径；
  其余（package specifier、绝对路径）原样。
- 发现顺序：先自动发现，后显式配置，显式配置可 remove 掉自动
  发现的插件。
- 配置的本地路径若是文件，警告
  `configured plugin path must be a directory` 并跳过（自动发现的
  独立 `.ts`/`.js` 文件是 legacy 形态，仍可加载）。
- list/inventory 跳过：remove 操作、`*`、`<prefix>.*`、
  `opencode.*` 内置 id。

## 发现目录

每个配置目录（全局 config、项目 `.opencode` 等）下的 `plugin/`
与 `plugins/` 子目录（`core/src/plugin/source-directory.ts`）。
子项按目标路径排序；`.ts`/`.js` 文件、目录、指向二者的符号链接
计入，其余忽略。

## 入口与 id

- 入口：server（子路径 `server`，其次包根）、tui、rpc、
  gui-experimental（Psychoscript `plugin.toml` 或 legacy
  `.cjs`/`.js` bundle，legacy 已不受支持并警告）。
- 本地目录无 `package.json` exports 时用根目录常规文件名；
  本小节实现该常规布局，exports map 解析待后续小节。
- 无 server 部分的插件 id：package 名，其次 `package.json` 的
  `name`，其次目录名。有 server 部分时 id 由插件定义给出。
- `plugin add` 落点：有 server 或 GUI 部分写全局配置；只有 TUI
  部分写 TUI 配置；都没有报错
  `Plugin package has no server, GUI, or TUI entrypoint: <package>`。

## Plugin.Info 与状态

`{ id?, source, features, state }`（`packages/schema/src/plugin.ts`）：

- source：`builtin` / `package { target, version?, outdated?,
  updating? }` / `local { path }` / `sdk`
- features：`server` / `tui` / `rpc` / `gui`，出现即 `true`
- state：`active`，或 `failed { error, ref? }`
- 变更事件：`plugin.updated`

## list 输出

`ID  VERSION  SOURCE` 表格，两空格分隔、按列宽补齐；行按 id
再按 target 排序；package 显示版本（缺失 `-`），local 显示
`local` 与路径，builtin/sdk 显示 `-` 与类型名；40/64 位 hex
版本截断为 7 位。TUI-only 目标去重且不与 server 行重复，id 为
`-`。无行时输出 `No plugins found`。`--builtin` 才含 builtin 行。

check 输出按 `Server` / `TUI` 分组，行格式
`  <name>[ <version>] (current|update available|check failed)`；
无 package 插件输出 `No package plugins found`；指定 target 未
配置报错 `Plugin is not configured: <target>`。add/remove/update
文案已逐字转录进 `lib/plugin.ml`。

## Hook 点与调用语义

域与名称（`core/src/plugin/hooks.ts`、
`packages/plugin/src/effect/*.ts`）：

- aisdk：`sdk`、`language`
- session：`fork`、`prompt`、`context`、`compaction`、`generate`、
  `title`、`experimental.model.resolve`、`model.request`、
  `http.request`、`http.response`、`experimental.ws.handshake`、
  `experimental.ws.send`、`experimental.ws.receive`、`retry`、
  `experimental.step`、`experimental.idle`
- permission：`evaluate`
- push：`send`
- shell：`create.before`
- tool：`execute.before`、`execute.after`

语义：按注册顺序依次调用，共享同一可变 event，后一个插件看到
前一个的修改；model 类 hook 可按 providerID 限定；注册随 scope
释放（dispose 只移除自己那条）。只有 `tool execute.before` 可
失败，失败即拒绝该次工具调用且后续回调不再运行；其余 hook
失败通道为 never。本小节实现通用 registry（注册/触发/查询/
dispose），各域 event 的具体字段随对应域小节接线。

## 加载失败诊断

- 入口缺失：`Plugin entrypoint not found: <target>`
- 默认导出不合规：`Plugin must export a default definition with
  an id and an effect or setup function.`（定义形态
  `{ id, effect }` 或 promise 形态 `{ id, setup }`）
- GUI options 非 JSON：`Plugin options must be JSON to reach its
  ./gui-experimental`
- 失败插件 state 为 `failed { error, ref? }`，其 hook 与 RPC
  handler 被移除，不影响健康插件（`core/test/plugin-failure.test.ts`）。

## JS 插件执行方式评估（不发明）

原版插件是 JS/TS 模块：server 入口由宿主运行时（Bun/Node）
`import` 加载，本地插件经 source 读取以支持热重载，package
插件经 npm 安装到缓存后加载；TUI 部分在 TUI 进程加载，RPC
部分随 server 入口。OCaml 版要 1:1 语义，必须真正执行这些
JS/TS 模块并提供同样的 host API（effect/promise 两形态、
各域 transform/hook、RPC、storage 等），不能用自创的 OCaml
插件格式替代——那会改变可观察语义。

候选路径（待主 agent/用户定夺，本小节不预设结论）：

1. 内嵌 JS 引擎（QuickJS 等经 OCaml 绑定）：单二进制，但要补齐
   Node/Bun API 面（fs、path、fetch、process、模块解析、TS
   转译），与原版行为逐项对齐成本高。
2. 子进程跑 Bun/Node 宿主：语义最接近原版（同一运行时 import
   同一模块），但产物不再是单二进制，且要定义 OCaml↔宿主的
   IPC 协议承载 hook/transform/RPC 调用与可变 event 回写。
3. 只支持发现/列举/配置，执行延后：list/check 等可观察行为
   先对齐，插件实际生效延后，属已知差距而非语义变更。

本小节落地的是与执行方式无关的部分：配置形状、发现、入口
解析、Info/状态、list/check/add/remove/update 文案、hook 点
清单与调用语义、加载失败诊断。执行方式定了之后再接线加载。

## 差距

- JS/TS 插件实际执行未实现（见上评估）。
- package.json exports map 入口解析、npm 安装/版本解析/更新
  检查未实现；`plugin add/check/update` 的网络与写配置动作
  未接线（文案与落点判定已备）。
- hook 各域 event 字段与 transform（agent/command/tool/provider
  等编辑器）未接线；registry 为通用形态。
- 插件热重载、文件监听、policy（plugin.use deny）未实现。
- `plugin list` 命令本身未接线到 cli（本小节不改 cli.ml），
  输出格式化已备。
