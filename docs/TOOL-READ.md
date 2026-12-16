# read 工具对齐记录

原版证据（只读纯文本核对，未编译/运行原版源码）：

- `packages/core/src/tool/plugin/read.ts`
  - 工具名 `name = "read"`，插件 id `opencode.tool.read`。
  - 输入 schema：`path`（string，File or directory to read）、
    `offset`（可选 int，1-based 行或目录条目）、`limit`（可选非负 int，
    默认且上限 2000）。`limit = 0` 报错
    `Limit must be a positive integer`。
  - 描述（非 codemode）：Read the contents of a file or directory.
    Supports text files, images, and PDFs. 每行以 `<line>: <content>`
    编号，目录条目一行一个，offset/limit 分段读。
  - permission：先经 FileAccess.authorizeRead，外部目录先
    `external_directory` 审批，再 `action: "read"`、
    `resources: [resource]`、`save: ["*"]`（见
    `packages/core/src/file-access.ts` authorizeRead）。
    resource 为工作目录内相对路径、外部为绝对路径。
  - 模型输出格式：`Read file <path>, lines <start>-<end>` 后逐行
    `<n>: <content>`；截断时尾行
    `[Output truncated. Continue reading with offset: <next>]`；
    offset 超过末尾返回尾部并注明
    `(offset <n> is past the end; the file has <total> lines)`；
    目录为 `Read directory <path>, entries <start>-<end>` 或
    `0 entries`；媒体为 `<Kind> read successfully` 加附件。
  - 不存在：`File not found: <input>`，可带
    `Did you mean one of these?` 建议（同名忽略大小写、同 stem
    不同扩展名、包含关系、拼写距离）；文件夹不存在时注明最近
    存在的父文件夹。另有同目录文件名规范化恢复与 reroot 建议。
  - 成功读取后发现附近 AGENTS.md/CLAUDE.md 注入会话指令；
    skill:// 虚拟路径走技能文件系统。
- `packages/core/src/tool/read-filesystem.ts`
  - 上限：`MAX_READ_LINES = 2000`、`MAX_READ_BYTES = 50 * 1024`、
    媒体摄入上限 20 MiB、超长行摘录 2000 字符、past-end 尾部
    默认 100 行。
  - 输出 schema 三种：text（offset、next?、content）、
    directory（next?、entries）、media（mime、name?、uri）。
  - 目录条目：目录在前并带 `/` 后缀，其余按名称排序，
    other 类型不显示；负 offset 读目录报错
    `A negative offset only works for files, and <resource> is a directory`。
  - 二进制（含 NUL）报错 `Cannot read binary file: <resource>`；
    非文件/目录报错 `Path is not a file or directory: <resource>`；
    媒体超限报错 `Media exceeds <n> byte ingestion limit: <resource>`。
  - 媒体 mime：image/png、image/jpeg、image/gif、image/webp、
    application/pdf（另有 audio/video 检测）。
  - 负 offset 从文件尾倒数；整文件未分页时 content 保留末尾换行。

## 本小节实现

- `lib/tool_read.ml`：name/id/description、input/output 类型、
  permission_requests（external_directory 在前、read 在后）、
  execute（authorize 回调按序审批后读文件/目录/媒体）、
  to_model_content（原版模型输出格式）、行号、2000 行与 50KB
  截断与 next、负 offset、past-end 尾部、超长行摘录、
  二进制/媒体/路径类型/不存在错误信息与 Did-you-mean 建议。
- `test/test_tool_read.ml`：整文件、分页截断、负 offset、
  past-end、limit=0、目录排序与负 offset、二进制、不存在建议、
  permission 请求形状。注：test/dune 未包含该测试（本小节不改
  test/dune），需手动编译运行，合并时把 test_tool_read 加入
  test/dune 的 names。

## 遗留差距

- 未接 session/run 工具调用链与 Permission 服务；authorize 为
  回调接口，拒绝信息为本地文案，原版 Permission.BlockedError
  文案待 permission 小节核对。
- 未实现 skill:// 虚拟路径、AGENTS.md/CLAUDE.md 指令发现注入、
  文件名规范化恢复（alternatePath）、reroot 建议、拼写距离建议
  （仅同名/stem/包含三档）。
- 媒体仅按魔数识别 png/jpeg/gif/webp/pdf，未做 audio/video
  检测与附件注入；uri 为 file:// 拼接，未做百分号编码。
- 文件整读入内存分页，未做原版分块扫描；超大文件内存占用不同。
- 目录排序用字节序近似 localeCompare；符号链接按 stat 目标类型。
