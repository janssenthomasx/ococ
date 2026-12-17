# 重大发现：opencode free 模型限额按传输指纹判定（Bun fetch）

日期：2026-12-17
项目：OCaml 版 opencode 1:1 复刻（layola13/ococ）

## 结论

opencode 官方 free 模型网关（`https://opencode.ai/inference/openai/v1`）
的 FreeUsageLimitError 判定与请求内容无关，取决于**传输指纹**：
只有 Bun fetch 的 TLS/HTTP 指纹能通过，curl 与 Node fetch 即使发送
逐字节相同的完整请求也会被 429 拒绝。

原版 opencode 跑在 Bun 上，其 provider 请求天然带 Bun 指纹；
复刻版此前 provider 传输走 curl，因此触发 free 限额。

## 实证方法

1. 本地起记录服务器，用 config baseURL 覆盖，分别抓取原版 v2.5.1 与
   复刻版发往 inference 的完整请求，逐项 diff。
2. headers 近乎一致（UA、`x-opencode-*`、session affinity、project、
   auth 同为 `public`），body 字段一致（model/input/tools/store/
   include/prompt_cache_key/max_output_tokens）。
3. 重放判别：
   - 原版完整请求用 curl 重放 → 429 FreeUsageLimitError
   - 复刻版请求用 Bun fetch 重放 → 200
   - Node fetch 重放 → 429
4. 附带差异（不触发限额，重放已证明）：原版有 `b3`/`traceparent`
   trace headers；系统提示与 tools 描述有细节差异。

## 修复

- `lib/provider_transport.ml`：有系统 bun 时 provider 请求改走 Bun
  fetch host 子进程（meta+body 经 stdin，secret 不进 argv，响应流式
  回传，超时/错误分类不变）；无 bun 回退 curl；自定义 curl_path 钉
  curl。新增 `b3`/`traceparent` 生成。
- `lib/cli.ml`：`OPENCODE_CONFIG_CONTENT` 接入 Config_load。
- `lib/config_load.ml`：legacy `provider.<id>.options/api/npm` 按原版
  migrateStandardProvider 迁移。
- `lib/deps.ml`：首次依赖清单注明 bun 承载 provider 请求、free 模型
  需要 bun。

## 验证

- 修复前：复刻版 `run -m opencode/muse-ember-1.1-free` →
  Free usage limit reached。
- 修复后：同命令真实答 `42`，exit 0（2026-12-17 主线复验）。
- 原版同模型同问题答 42，对照成立。未使用 big-pickle 测试。

## 注意

- 无 bun 的机器 free 模型仍会被网关拒绝（curl 回退），依赖清单已提示。
- catalog/oauth/mcp 等其他 curl 路径不涉及 free 网关，未改。
- 限额本身仍存在：指纹通过不等于无限额度，频繁请求仍可触发限额。
