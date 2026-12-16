# provider / model / auth 对齐核对

全部和 opencode 一样、不要原创。本节只做基础：model 引用解析、
provider 环境变量约定、auth/models/凭据存放的核对记录。
证据来自原版源码纯文本（HEAD 8db90e87）与已安装二进制
v2.5.1 的 `--help`，未实际登录、未联网拉模型。

## model 引用

- 格式 `provider/model` 或 `provider/model#variant`；model id
  本身可含 `/`。`run -m` 的 help 写的是
  `provider/model#variant`，`mini -m` 写的是 `provider/model`。
- 解析在 `packages/schema/src/model.ts` 的 `Model.Ref.parse`：
  第一个 `/` 分开 provider，provider 后的第一个 `#` 分开
  variant。无 `/`、provider 为空、model 为空、provider 含
  `#`、variant 为空或含 `#` 时抛
  `Invalid model reference: <input>`。
- OCaml 实现 `lib/model_ref.ml` 与上面逐条一致，错误文案相同。
- 配置里的短格式由 `packages/schema/src/config/model.ts` 的
  `ConfigModel.Selection` 定义：字符串
  `provider/model[#variant]`，或对象
  `{providerID, model, variant?}`，解码后统一成对象形式。

## config 字段

- 顶层 `model`（`packages/schema/src/config.ts`）：
  `ConfigModel.Selection`，可选，说明是
  “Default model to use when no session or agent model is
  selected”。不写就没有默认模型，不发明默认值。
- 顶层 `providers`：`Record<string, ConfigProvider.Info>`
  （`packages/schema/src/config/provider.ts`）。provider 条目
  可含 `name`、`env`（环境变量名数组）、`package`、
  `settings`、`headers`、`body`、`models`、`identity`、
  `discovery` 等。
- `providers.<id>.settings.apiKey` 是配置里直接给的 key，
  由 `packages/core/src/plugin/provider/configured.ts` 读取，
  空字符串视为未设置。
- `providers.<id>.env` 覆盖内置环境变量名单：
  `packages/core/src/config/plugin/provider.ts` 把配置的
  `env` 注册为该 provider 的 env 认证方式。
- 配置文本支持 `{env:VAR}` 与 `{file:path}` 替换
  （`packages/core/src/config/variable.ts`），缺失时替换为空。

## provider 环境变量

内置名单来自 models.dev 快照
`packages/core/src/models-dev/snapshot.txt` 的 provider `env`
字段（`SourceProvider.env`，见
`packages/core/src/models-dev.ts`），个别 provider 插件再补充
（`packages/core/src/plugin/provider/`）。已核对的例子：

- opencode: `OPENCODE_API_KEY`
- anthropic: `ANTHROPIC_API_KEY`
- openai: `OPENAI_API_KEY`
- google: `GOOGLE_API_KEY`、`GOOGLE_GENERATIVE_AI_API_KEY`、
  `GEMINI_API_KEY`
- google-vertex: `GOOGLE_VERTEX_PROJECT`、
  `GOOGLE_VERTEX_LOCATION`、`GOOGLE_APPLICATION_CREDENTIALS`，
  插件另有 `GOOGLE_VERTEX_API_KEY`
- github-copilot: `COPILOT_GITHUB_TOKEN`
- azure: `AZURE_RESOURCE_NAME`、`AZURE_API_KEY`，插件另有
  `AZURE_COGNITIVE_SERVICES_API_KEY`
- amazon-bedrock: `AWS_ACCESS_KEY_ID`、
  `AWS_SECRET_ACCESS_KEY`、`AWS_REGION`、
  `AWS_BEARER_TOKEN_BEDROCK`
- openrouter: `OPENROUTER_API_KEY`；groq: `GROQ_API_KEY`；
  mistral: `MISTRAL_API_KEY`；xai: `XAI_API_KEY`；
  deepseek: `DEEPSEEK_API_KEY`
- 网关类插件：bifrost `BIFROST_API_KEY`、kong `KONG_API_KEY`、
  litellm `LITELLM_API_KEY`/`LITELLM_PROXY_API_KEY`、portkey
  `PORTKEY_API_KEY`、databricks `DATABRICKS_TOKEN`、neon
  `NEON_AI_GATEWAY_TOKEN`、cloudflare-workers-ai
  `CLOUDFLARE_API_KEY`/`CLOUDFLARE_WORKERS_AI_TOKEN`/
  `CLOUDFLARE_API_TOKEN`、snowflake-cortex
  `SNOWFLAKE_CORTEX_TOKEN`/`SNOWFLAKE_CORTEX_PAT`

读取约定：空值视为未设置，取第一个非空
（`packages/core/src/integration.ts` 按 truthy 过滤，
`packages/core/src/plugin/provider/discovery.ts` 取第一个
truthy）。OCaml 实现 `lib/provider_env.ml` 只保存名单与读取
约定，不保存任何真实 key。

## auth 命令

- `auth list [--format default|json]`，说明
  “list integrations and credentials”。实现
  `packages/cli/src/commands/handlers/auth/list.ts`：连
  server 拉 integrations，只列有 connection 的；default
  格式每行 `integration  source  stored|environment`，无
  结果时输出 `No authenticated integrations`；json 格式输出
  `{id, name, connections}` 数组。
- `auth login [target] [--method id] [--answer key=value]`，
  说明 “connect an integration”；target 是 integration ID、
  名称或 well-known provider URL。实现
  `handlers/auth/login.ts`：交互选择 integration 与登录
  方式（key / oauth / command / external），key 方式隐藏
  输入后经 server 保存凭据。无交互终端且未给 target 时
  报错要求传 integration ID 或名称。
- 另有 `auth logout`、`auth export`、`auth import`、
  `auth switch` 与顶层 `login` 别名。export 把存好的凭据
  （含 secret）以 JSON 打到 stdout，import 从文件读回。

## models 命令

- `models`，说明 “List all available models”。实现
  `packages/cli/src/commands/handlers/models.ts`：连
  server，等插件就绪，按当前目录拉 model list，每行输出
  `providerID/modelID`，按字典序排序，无模型时无输出。

## 凭据存放

- 凭据存在 server/core 的 SQLite 数据库里，不在
  `auth.json`。数据库路径与全局路径一致：
  data 目录下 `opencode.db`（`debug paths` 实测
  `~/.local/share/opencode/opencode.db`，遵循 XDG）。
- 表 `credential`（`packages/core/src/credential/sql.ts`）：
  `id` 主键、`integration_id`、`label`、`value`（JSON）、
  `connector_id`、`method_id`、`active` 与时间戳。
- `value` 形状（`packages/schema/src/credential.ts`）：
  `{type:"key", key, metadata?}`、
  `{type:"oauth", methodID, refresh, access, expires,
  metadata?}`、`{type:"external", methodID, metadata?}`。
  凭据 id 形如 `cred_<ascending>`，每个 integration 有一个
  active 凭据。v2.1 前的旧 key 形状由
  `packages/schema/src/credential-legacy.ts` 兼容解码，
  export 文件也用该兼容形状。
- 环境变量 connection 不落库，`auth list` 里以
  `environment` 类型、变量名为 source 显示。

## 本节实现与遗留差距

- 已实现：`lib/model_ref.ml`（引用解析与原版错误文案）、
  `lib/provider_env.ml`（环境变量名单、configured env 覆盖、
  config model 读取约定）、`test/test_model_ref.ml`。
- 未实现：auth/models 命令本身（依赖 service/server 协议
  小节）、凭据库读写（依赖存储小节）、provider 插件与
  models.dev 全量名单同步、config 文件解析（依赖配置发现
  小节）、对象形式 model selection 的解码。
- `test/test_model_ref.ml` 未接入 `test/dune`（本节不改该
  文件），合并时需把 `test_model_ref` 加进 tests 名单。
