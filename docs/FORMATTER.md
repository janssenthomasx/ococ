# Formatter

对齐原版 `packages/core/src/formatter.ts`、
`formatter/builtins.ts`、`config/plugin/formatter.ts` 与
`schema/src/config/formatter.ts`（只读纯文本对照）。

- 配置：`formatter` 为 boolean 或 name → entry
  （disabled/command/environment/extensions）。文档低到高合并：
  boolean 重置此前全部，object 按名逐字段覆盖、environment 按键
  合并。未提及或 `false` 时注册表为空（内置也不跑）；`true` 只启用
  内置；object 为内置加覆盖（disabled 移除、command/extensions/
  environment 覆盖，无 command 的自定义项不跑，覆盖内置且省略
  command 时保留内置探测）。
- 内置表顺序与扩展名逐项照抄：gofmt、mix、oxfmt、prettier、biome、
  zig、clang-format、ktlint、ruff、air、uv、rubocop、standardrb、
  htmlbeautifier、dart、ocamlformat、terraform、latexindent、gleam、
  shfmt、nixfmt、rustfmt、pint、ormolu、cljfmt、dfmt。探测语义照抄：
  PATH + global bin、package.json 依赖 + Npm.which、biome 配置、
  .clang-format/.ocamlformat 上溯、ruff 配置/依赖、air/uv --help
  校验、pint composer 依赖与 ./vendor/bin/pint。
- 执行：仅本地目标；按注册顺序试扩展名匹配项（path.extname 语义），
  `$FILE` 每参数只替换首处，cwd 为 location 目录，environment 叠加
  进程环境，stdin/stdout/stderr 忽略；首个 exit 0 成功即停，spawn
  失败/非零继续下一项。成功解析的命令按 formatter 对象缓存，
  false 不缓存，reload 重建并清缓存；transform 注册按序重放。
- edit/write 经 FileWrite.commit 语义：写入后格式化、BOM 同步回
  写入时 BOM；edit 以最终磁盘文本算 diff（formatter 改文件后返回
  false 也重读），write diff 用格式化后文本，patch 沿用既有
  format_file 注入。Tool_loop context 携带 Formatter 服务，
  Session_runner/Runner_multistep 透传。

差距：cli 构造 Formatter 并喂入 runner 的接线未做（本小节不改
cli.ml）；Npm.which 缺失时用 npm CLI 装入同一 cache 布局（原版
Arborist 进程内安装），npm 不在 PATH 时探测为未启用；日志走注入
回调，无原版结构化日志字段；Windows PATHEXT/app execution alias
未做（Linux 目标）。
