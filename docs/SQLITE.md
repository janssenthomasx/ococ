# SQLite 持久化核对记录

目标：session/message/credential 落到原版同名的 `opencode.db`，
表形状与语义 1:1 对齐原版，内部实现是 OCaml。

## 原版证据（只读纯文本核对）

- `packages/core/src/database/database.ts`：打开文件库前把文件及
  `-wal`/`-shm` 侧车收紧到 `0600`（非 Windows）；连接后依次
  `PRAGMA journal_mode = WAL`、`synchronous = NORMAL`、
  `busy_timeout = 5000`、`cache_size = -64000`、`foreign_keys = ON`；
  相对路径拼到 data 目录，`:memory:` 是内存库。
- `packages/core/src/session/sql.ts` + `database/schema.gen.ts`：
  session 表名是 `session_v2`（不是 `session`），列序
  id/project_id/workspace_id/parent_id/fork_session_id/fork_boundary/
  slug/directory/path/title/version/share_url/summary_*/metadata/
  cost/tokens_*/revert/permission/agent/model/time_created/
  time_updated/time_busy/time_idle/time_viewed/idle_outcome/
  time_compacting/time_archived/time_suspended/resume_attempts，
  `project_id` 外键到 `project(id)` ON DELETE CASCADE，索引
  `session_v2_project_idx`、`session_v2_workspace_idx`、
  `session_v2_parent_time_updated_idx`、
  `session_v2_time_suspended_idx`（partial）。
- `session_message`：id/session_id/type/seq/time_created/
  time_updated/data，`session_id` 外键级联删除，唯一索引
  `(session_id, seq)`，另有 type/seq、time_created/id、
  time_created 索引。`data` 是 JSON 文本且不含 id/type（两列承载）；
  读取时 `history.ts` 以 `{...data, id, type}` 还原。
- `session_part`：assistant content 默认拆行存储
  （`experimental.part_rows` 默认开），message 行只留
  `content: []` 信封；part 行
  message_id/session_id/ordinal/type/call_id（tool 时为 call id，
  否则 NULL）/time_created/time_updated/data，data 含 type；
  读取时 part 行排在内联 content 之前合并。
- `packages/core/src/credential/sql.ts`：`credential` 表
  id/integration_id/label/value(JSON 文本)/connector_id/method_id/
  active(integer 布尔，可空)/time_created/time_updated。
  `credential.ts` 语义：列表按 active、time_created、id 升序；
  当前选择按 active、time_created、id 降序取首行（NULL active 的
  legacy 行也可被选中）；create 默认 label `default`，除
  `activate:false` 且已有凭据外新行成为选择，legacy 选择先钉
  active=1；remove 删掉选择时提升剩余最新一行；
  integration_id 为 NULL 的 legacy 行读时跳过。
- `session/store.ts`：list 按 time_updated、id 同向排序，title
  搜索走 GLOB titlePattern（`%`→`*`、`_`→`?`、大小写字母展开为
  字符类、GLOB 元字符转字面）；messages 按 seq 排序。
- `session/info.ts` fromRow：model JSON 缺 variant 时读作
  `default`。

## 后端选型评估

- 系统 `sqlite3` CLI（本机 3.45.1，`/usr/bin/sqlite3`）：零新
  OCaml 依赖；真实 SQLite 语义（WAL、外键、事务、GLOB）；
  长驻子进程使 `:memory:` 与跨语句事务可用。代价：运行时依赖
  外部二进制、每 store 一个进程、无 prepared statement
  （以 hex 字面量 `CAST(x'..' AS TEXT)` 传参防注入，结果列
  hex 编码回传）、吞吐低于进程内绑定。
- OCaml `sqlite3` 绑定 5.4.2（MIT，opam 元数据核对）：依赖
  dune-configurator 与 conf-sqlite3（build），需要 libsqlite3
  开发头文件；本机无 `/usr/include/sqlite3.h`，引入即新增系统
  依赖与构建面。性能与类型安全更好，是后续可替换后端。
- 结论：本小节用 CLI 后端，不引入新依赖；`Sqlite_store` API
  按绑定后端同样的形状设计，换后端不改调用方。SQL 只用
  SQLite 3.39.4 前已有的语法（原版 macOS 下限），RETURNING
  （3.35+）以内，实际未用。

## 实现（lib/sqlite_store.ml）

- `open_store ?sqlite3 path` / `open_default`（Global_paths.db，
  已含 OPENCODE_DB/XDG 规则）/ `close`；打开时建父目录、
  0600 收紧、原版五条 PRAGMA、建表（IF NOT EXISTS）与索引。
  只建本小节五表：`project`（外键目标）、`session_v2`、
  `session_message`、`session_part`、`credential`，列序/类型/
  默认值/外键/索引名与 schema.gen 一致。
- session：`create_session`（已存在 id 返回已记录行、父不存在
  Not_found）、`put_session`、`save_session`（行+历史整体替换，
  单事务）、`get_session`（含历史）、`list_sessions`
  （order/parent/search GLOB/directory/project/archived/limit，
  默认 desc、limit 50，列表不载历史同原版 Info）、`children`、
  `remove_session`（递归删后代，消息/part 外键级联）。
  `Session.t` 尚缺 project/directory/slug/version，新行插入需
  显式传 `session_location`，不发明默认值。
- message：`append_message`（seq = max+1，首条 0，单事务并
  touch session time_updated）、`messages`（order/limit/type）、
  `get_message`、`update_message`（换 data 与 part 行）、
  `delete_message`（part 级联）。data 去 id/type，assistant
  content 拆 `session_part`、信封 `content: []`。
- credential：`credential_create/list/all/get/active/activate/
  update/remove`，语义同上；value 以 Credential JSON 文本存
  `value` 列，connector_id/method_id 写 NULL（原版 insert
  同样不写）。
- project：`upsert_project`（sandboxes `[]`，冲突只更新 vcs，
  同原版 upsertProject）、`get_project`。
- 错误：`.bail on` 下 SQL 错误使 CLI 退出，EOF 前无哨兵即
  `Sqlite_error` 带 CLI stderr；文件库下次操作自动重连
  （未提交事务已回滚），`:memory:` 不可重开。单脚本 30s 超时
  杀进程。`exec` 是低层逃生口，调用方自负 SQL，类型化 CRUD
  从不拼接未转义输入。

## 测试（test/test_sqlite_store.ml）

内存库：schema 形状断言（表/列/外键/索引名）、外键拦截无
project 的 session、create/已存在/缺父、list 排序/parent/
search/directory/project/archived、注入形 title 只作数据、
model variant 默认、append seq 0/1/2、data 去 id/type 与
`content: []`、part 行 type/call_id、messages desc/type/limit、
get_session 历史往返相等、update/delete message 与 part 级联、
save_session 替换、递归 remove、credential 全语义与 legacy
NULL 行。文件库：WAL、0600、重开持久化。
注意 test/dune 未注册本测试（主 agent 集成时登记），本地以
ocamlfind 手工编译运行通过，`dune build` 通过。

## 差距

- 未接线：cli/service/run/TUI 仍用内存 store；本小节只交付
  持久化层与往返。
- 原版其余表（event/event_sequence/session_inbox/blob*/kv/
  permission 等）与 migration 链未建；打开原版已有库时只补
  五表 IF NOT EXISTS，不跑原版 migration、不导入 legacy
  auth.json、不做 v1 迁移。
- seq 由 session_message max+1 推导，未实现 event_sequence
  游标与 durable event 投影；与原版同库混写时 seq 可能与
  事件流不一致。
- Session.t 子集之外的列（cost/tokens/metadata/permission/
  revert/fork/share/summary/time_* 状态列）只建表不读写，
  更新 session 时保留原值。
- message 变体仍限现有 Message.t（location-switched/skill/
  shell/compaction 未建模，读到即 Decode_error）；media blob
  外置（blob_v2/blob_ref_v2）未实现，文件内容内联在 data。
- titlePattern 只折 ASCII 大小写，原版还折单字符 Unicode
  大小写形式。
- CLI 后端：外部 sqlite3 二进制依赖、每 store 一进程、
  SQL 错误后文件库重连而内存库失效、结果全量物化；
  换 OCaml sqlite3 绑定需先补 libsqlite3 开发头文件。
