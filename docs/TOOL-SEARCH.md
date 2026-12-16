# glob / grep 工具对齐记录

原版证据（只读纯文本核对，未编译/运行原版源码）：

- `packages/core/src/tool/plugin/glob.ts`
  - 工具名 `name = "glob"`，插件 id `opencode.tool.glob`，
    `codemode: false`。
  - 描述：Search file paths using a glob pattern (examples:
    "**/*.ts", "src/**/*.tsx")。
  - 输入 schema：`pattern`（string，Glob pattern to match files
    against）、`path`（可选，Directory to search. Defaults to the
    current working directory.）、`hidden`（可选 bool，Include
    hidden files and directories (default: false).）、`limit`
    （可选 PositiveInt，Maximum number of matching files to return
    (default: 100)）。
  - 输出 schema：`FileSystem.Entry` 数组，Entry 为
    `{path, type: "file" | "directory"}`，glob 结果 type 恒为 file，
    path 相对 location 目录。
  - permission：先 `authorizeExternal`（外部目录
    `external_directory`），再 `action: "glob"`、
    `resources: [pattern]`、`save: ["*"]`，metadata 含
    root/path/hidden/limit。
  - 搜索路径不存在报错 `Search path does not exist: <path>`；
    不是目录报错 `Search path is not a directory: <path>`；
    非法 glob 报错 `Invalid glob in pattern <rg 错误>`；
    其他失败 `Unable to find files matching <pattern>`。
  - 模型输出：每行一个绝对路径；无结果 `No files found`；截断时
    空行加 `(Results are truncated: showing first <n> results.
    Consider using a more specific path or pattern.)`。
    metadata 为 `{count, truncated}`。
- `packages/core/src/tool/plugin/grep.ts`
  - 工具名 `name = "grep"`，插件 id `opencode.tool.grep`，
    `codemode: false`。
  - 描述：Search file contents using ripgrep's regular expression
    syntax or literal text matching. Use it to locate specific code,
    symbols, or text patterns, and narrow searches with `path` or
    `include`. Returns matching file paths, line numbers, and line
    previews。
  - 输入 schema：`pattern`（string，非空，空报错
    `Pattern must not be empty`）、`path`（可选，File or directory
    to search. Defaults to the current working directory.）、
    `include`（可选 glob 过滤）、`literal`（可选 bool，默认
    false）、`caseSensitive`（可选 bool，默认 true）、`limit`
    （可选 PositiveInt，默认 100）。
  - 输出 schema：`FileSystem.Match` 数组，Match 为
    `{entry, line, offset, text, submatches}`，Submatch 为
    `{text, start, end}`；text 保留行尾换行，entry.path 相对
    location 目录。
  - permission：先 `authorizeExternal`，再 `action: "grep"`、
    `resources: [pattern]`、`save: ["*"]`，metadata 含
    root "."/path/include/literal/caseSensitive/limit。
  - 非法 include glob 报错 `Invalid glob in include <rg 错误>`；
    非法正则报错 `Invalid regex pattern: <rg 错误>`；其他失败
    `Unable to grep for <pattern>`；路径不存在同 glob。
  - 模型输出：`Found <n> matches` 后按文件分组，文件绝对路径加
    冒号，匹配行 `  Line <line>: <text>`，文件间空行；无结果
    `No matches found`；整体按 tool output 上限 50 KiB 截断并留
    截断提示位置，截断提示同 glob。长行多匹配时行号后注
    ` (<count> matches, showing the first)`，count 达 100 显示
    `100+`。metadata 为 `{matches, truncated}`。
- `packages/core/src/ripgrep.ts`
  - glob 参数：`--no-config --files [--hidden] --glob=<pattern>
    [--glob=!**/.*] --glob=!**/.git/** .`，hidden 为 true 时加
    `--hidden` 且不加隐藏排除；正 glob 会覆盖 rg 隐藏过滤，故
    隐藏排除在 limit 前生效。
  - grep 参数：`--no-config --json --hidden --no-messages
    [--fixed-strings] [--ignore-case] [--glob=<include>]
    --glob=!**/.git/** -- <pattern> <file|.>`。
  - 上限：`MAX_SUBMATCHES = 100`、`MAX_LINE_CHARS = 2000`（长行
    以首个匹配为中心预览，两端省略号）、stderr 收集 8 KiB；
    非 UTF-8 数据 rg 以 base64 `bytes` 返回。
  - 退出码：0 有结果、1 无结果、2 错误（glob 解析错误提取
    `error parsing glob ` 后文案，正则错误识别
    `regex parse error` / `error parsing regex`）。
- `packages/core/src/tool/search.ts`、`filesystem.ts`
  - `DEFAULT_SEARCH_LIMIT = 100`、`DEFAULT_SEARCH_TIMEOUT_MS =
    30000`；多取一条判断截断；超时报错 `Search timed out after
    30 seconds. Consider using a more specific path or pattern.`；
    无 ripgrep 时 `Search is not available on <env> yet.`。
- `packages/core/test/tool-search.test.ts` 核对了隐藏文件在 limit
  前过滤、默认 limit 截断、空 pattern、文件/目录 path、无匹配、
  非法正则、外部目录审批等行为。

## 本小节实现

- `lib/tool_glob.ml`：name/id/description、input/entry/result
  类型、permission_requests（external_directory 在前、glob 在
  后，含 metadata）、execute（authorize 回调按序审批后以原版
  参数调用 ripgrep 二进制）、to_model_content（绝对路径、
  No files found、截断提示）、默认 limit 100 多取一条判截断、
  30 秒超时、非法 glob/路径错误文案。ripgrep 定位顺序为
  `OPENCODE_RIPGREP_PATH` 环境变量、再 PATH 中的 `rg`。
- `lib/tool_grep.ml`：name/id/description、input/match/submatch
  类型、permission_requests、execute（原版 rg 参数与 JSON
  解析、base64 bytes、长行 2000 字符中心预览、submatches 上限
  100）、render/to_model_content（Found 分组格式、50 KiB
  预算、截断提示、多匹配注记）、空 pattern/非法正则/非法
  include 文案。
- `test/test_tool_search.ml`：隐藏过滤与 .git 排除、无结果、
  截断、非法 glob、路径错误、permission 形状、grep 文件/目录/
  大小写/literal/include/limit、空 pattern 与非法正则/include。
  注：test/dune 未包含该测试（本小节不改 test/dune），手动
  ocamlc 编译运行通过，合并时把 test_tool_search 加入
  test/dune 的 names。

## 遗留差距

- 未接 session/run 工具调用链与 Permission 服务；authorize 为
  回调接口，拒绝信息为本地文案。
- ripgrep 二进制未做原版的下载/校验/私有目录安装
  （ripgrep/binary.ts），仅用环境变量或 PATH 中的 rg；无 rg 时
  报错文案中的环境名固定为 local。
- limit 非正数的 schema 校验文案为本地文案，原版为 Effect
  Schema 的 PositiveInt 校验错误格式，待工具调用层统一。
- 长行预览按 UTF-8 码点切分，原版按字素簇（TextBoundary）；
  多匹配注记的长行判断用字节数近似原版字符数。
- 结果顺序即 ripgrep 输出顺序，与原版一致；未做原版的
  environment/machine 跨环境搜索。
