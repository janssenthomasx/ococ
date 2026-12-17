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

## 附：不用 Bun 能否复刻指纹（2026-12-17 专项）

### 指纹 diff（本地抓 ClientHello + HTTP 明文）

| 层 | Bun 1.4.4 | curl 8.5/OpenSSL 3.0 | Node |
|---|---|---|---|
| TLS 栈 | BoringSSL（源码 ssl_config.rs 默认配置，ACCEPT_ENCODING=gzip, deflate, br, zstd 在 src/http/lib.rs:936） | OpenSSL | OpenSSL（新版） |
| Ciphers | 17 个：1301,1302,1303,c02b,c02f,c02c,c030,cca9,cca8,c009,c013,c00a,c014,009c,009d,002f,0035 | 31 个，1302 开头，含 009f/ccaa/00ff 等 | 50 个，1302 开头 |
| Extensions 顺序 | 23,65281,10,11,35,16,5,13,18,51,45,43（+SNI） | 11,10,16,22,23,49,13,43,45,51,21 | 65281,11,10,35,16,22,23,13,43,45,51 |
| Groups | 11ec(X25519MLKEM768),001d,0017,0018；key shares 11ec+001d（hello 约 1477B） | 001d,0017,001e,0019,0018,0100-0104；share 001d | 11ec,001d,0017,001e,0018,0019,0100,0101；shares 11ec+001d |
| ALPN | http/1.1 only | h2,http/1.1 | http/1.1 |
| Sigalgs | 0403,0804,0401,0503,0805,0501,0806,0601,0807,0603,0201 | 20 个含 0808-080b/030x/0402 等 | 26 个含 0904-0906/081a-081c 等 |
| EC point formats | 00 | 00,01,02 | 00,01,02 |
| JA3 hash | 5260242a2eb12c71995767c24569bff5（无 SNI 抓取） | 78f0dc5ac5b19daf131a133cfdee9691 | a44663b9db6ccaa680f6174478197a2f |
| HTTP/1.1 | 用户 header 原样大小写在前，Connection: keep-alive、User-Agent: Bun/x（未覆盖时）、Accept: */*、Host 靠后、Accept-Encoding: gzip, deflate, br, zstd | Host 首行、User-Agent: curl/x、Accept、用户 header 小写原样 | 全小写，host/connection 首行，accept-language/sec-fetch-mode 注入，accept-encoding: gzip, deflate |

### 判别实验（完整复刻请求重放，Bun 对照同刻 200）

- 最小 body 即使 Bun 也 429：companion headers/body 仍是必要条件。
- curl 原样重放完整请求：429。
- curl --http1.1 + Bun 式 header 顺序/Accept-Encoding：429。HTTP 层不是判别层。
- curl --ciphers 改 Bun TLS1.2 列表顺序 + --curves X25519:P-256:P-384：429。
- Python ssl（ALPN http/1.1 + Bun cipher 子集 + Bun header 顺序）：429。
- Node 完整请求重放（有 MLKEM group/share）：429。MLKEM 单因素不是钥匙。
- Bun 同刻对照：200。排除真限额。

结论：网关看的是完整 TLS ClientHello 指纹（JA3/JA4 级，cipher/ext/group/sigalg 顺序全量敏感），不是单项特征。

### 可行性评估

- 系统 OpenSSL 3.0 无法发出 Bun 形状 hello：无 MLKEM group、extension 顺序/sigalgs/ec-formats 不可控、cipher 列表含 TLS1.3 套件顺序不可调。
- 理论路径：手写 ClientHello（Bun 形状）+ 自实现 TLS 1.3 record/key-schedule，加密原语走系统 libcrypto C stub（X25519/HKDF/AES-GCM/ChaCha20-Poly1305）。工作量约 800-1200 行，含证书验证、HRR、alert、session ticket、key update 等边界；且 key share 含 X25519MLKEM768 时服务端可能选中该组，需要 ML-KEM768 解封装（libcrypto 3.0 无），这是最大风险点。
- 本专项原型未完成端到端验证，不宣称可复刻。成本/风险显著高于保留 bun 可选依赖：当前方案（有 bun 走 Bun fetch、无 bun 回退 curl 并在依赖清单提示 free 需要 bun）维持不变。
- 若未来要去掉 bun 依赖，建议先做 MLKEM 选中行为与手写 hello 的独立原型验证，再决定投入。
