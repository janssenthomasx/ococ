# edit/write/patch 工具对齐记录

原版证据（只读纯文本核对，未编译/运行原版源码）：

- `packages/core/src/tool/plugin/edit.ts`
  - 工具名 `edit`，插件 id `opencode.tool.edit`，permission action
    `edit`，非 codemode 时 `codemode: false`；full codemode 时
    pinned 并使用短描述。描述文案照抄。
  - 输入 schema：`path`（File to edit）、`oldString`（Exact text to
    find and replace）、`newString`（must differ）、`replaceAll`
    可选 bool 默认 false。输出 schema 为 string，模型输出
    `Edited <resource> (<n> replacement[s])`，metadata.files 带
    FileDiff。
  - 校验顺序：oldString 与 newString 相同报
    `No changes to apply: oldString and newString are identical.`；
    oldString 为空报 `oldString must not be empty. Use write to
    create or overwrite a file.`，都在解析路径前。
  - 匹配三档：精确；排版引号/破折号/空格变体归一；逐行忽略尾随
    空白。CRLF 文件按 LF 视图匹配、偏移映射回源文件、替换行
    保留原区域行尾；old/new 只差 `\r` 时按精确字节改行尾。
  - 0 匹配报 `Could not find oldString in <path>. It must match
    exactly, including whitespace and indentation.`，且仅当 read
    已允许时附 miss hint（newString 已在文件内，或最接近的行，
    最多 12 行、每行截 200 字符）。多匹配且非 replaceAll 报
    `Found <n> matches for oldString, but expected exactly one...`。
    替换后与原文相同报 No changes 两档文案。
  - 文件不存在 `File not found: <path>`；目录
    `Path is a directory, not a file: <path>`；非 UTF-8
    `Unable to edit <path>: file is not valid UTF-8...`。
  - permission：先 external_directory（外部路径），读文件算 diff
    预览后 assert `edit`，resources=[resource]、save=["*"]、
    metadata.files=[preview]；拒绝不泄露 oldString 是否匹配
    （匹配错误在 edit 审批之后才报）。
- `packages/core/src/tool/plugin/write.ts` 与 `file-write.ts`
  - 工具名 `write`，插件 id `opencode.tool.write`，permission
    action 同样是 `edit`。输入 `path` + `content`，输出 string：
    `Created file successfully: <resource>` 或
    `Wrote file successfully: <resource>`。缺失父目录自动创建。
  - 顺序：解析目标并审批 external_directory，读现有内容算 diff
    预览（added/modified），审批 edit 后写入并跑 formatter。
- `packages/core/src/file-mutation.ts`、`util/bom.ts`
  - 写入保留已有 UTF-8 BOM 且至多一个 BOM；edit 读可编辑文本时
    拒绝非 UTF-8。同一文件变更串行加锁。
- `packages/core/src/tool/plugin/file-diff.ts` 与
  `packages/schema/src/file-diff.ts`
  - FileDiff.Info：file/patch/additions/deletions/status
    （added/deleted/modified）。patch 为 diff 包 structuredPatch
    （4 行上下文）+ formatPatch 格式：`Index: <file>`、67 个 `=`、
    `---`/`+++`、hunk 头、无末尾换行标记。从空文件或到空文件
    走 whole 特例。
- `packages/core/src/tool/plugin/patch.ts`
  - 工具名 `patch`，插件 id `opencode.tool.patch`，permission
    action `edit`，输入 `patchText`，结构化输出为空对象，模型
    内容 `Success. Updated the following files:` 后逐行 A/D/M。
    本小节只落名称/id/描述/输入形状，patch 应用待后续小节。

## 本小节实现

- `lib/tool_edit.ml`：Edit/Write/Patch 身份与描述、输入/结果类型、
  permission_requests（external_directory 在前、edit 在后，带 diff
  预览）、authorize 回调按序审批、edit 三档匹配与 CRLF/行尾保留、
  miss hint、BOM 保留、非 UTF-8 拒绝、write 建父目录与
  Created/Wrote 输出、file_diff（structured patch 与 whole 特例）。
- `test/test_tool_edit.ml`：精确编辑与 diff、错误文案、replaceAll、
  Unicode 档、尾随空白档、CRLF 保留、miss hint 门控、permission
  顺序与拒绝不写、非 UTF-8、BOM、write 创建/覆盖、whole diff。
  注：test/dune 未包含该测试（本小节不改 test/dune），手动编译
  运行通过，合并时把 test_tool_edit 加入 test/dune 的 names。

## 遗留差距

- 未接 session/run 工具调用链与 Permission 服务；authorize 为回调
  接口，拒绝文案 `Permission denied: <action>` 与原版
  BlockedError 一致，但 required/feedback 等未建模。
- formatter 已实现（见 docs/FORMATTER.md）：写入后跑 formatter，
  edit/write/patch diff 以格式化后文本为准；cli 喂入接线未做。
- patch 工具只有身份与输入形状，未实现 Patch.parse/derive 的
  add/delete/update/move 应用与多文件 permission 汇总。
- external_directory 的 save 未做项目根上溯（原版 save 为项目根
  `/*`），本小节为父目录 `/*`，与 read 小节一致。
- 机器路径（environment/machine 前缀）、符号链接目标语义、并发
  文件锁未实现；diff 的 LCS 与 diff 包 Myers 在等价最优解并列时
  可能选不同 hunk 边界。
- miss hint 的 distinct 判断用码点近似原版 Unicode 字母/数字类。
