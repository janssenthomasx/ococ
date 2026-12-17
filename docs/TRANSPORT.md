# Provider HTTP 传输对齐核对

1:1 语义复刻 opencode。证据来自原版源码纯文本（HEAD 8db90e87）：
`packages/ai/src/route/{executor,executor-service,auth,send}.ts`、
`packages/ai/src/schema/{options,errors}.ts`、
`packages/ai/src/protocols/shared.ts`（jsonPost）、
`packages/core/src/model-retry.ts`。未用真实 key 联网，
用本地 mock server 验证。

## 选型：系统 curl 子进程

- OCaml TLS/HTTP 库评估：`tls`（ocaml-tls）+ `x509` + `mirage-crypto`
  依赖链重且需自研 HTTP/1.1 与证书校验接线；`cohttp` 拉入
  Lwt/Async 运行时选型；`curl` OCaml 绑定需 libcurl 开发头且
  opam 包维护弱。当前阶段引入任一都会把运行时/依赖决策绑死。
- 系统 curl：证书校验、TLS、代理环境变量、HTTP/2 都由成熟
  实现承担；产物不增依赖。代价是每请求一个子进程、错误码
  需映射、mTLS/自定义 fetch 等原版能力暂缺（见差距）。
- 密钥不进 argv：请求头经继承的 config pipe（`/dev/fd/N`）
  传给 `curl -K`，JSON body 经 stdin。父端 fd 全部
  close-on-exec，避免写端泄漏进子进程导致读不到 EOF
  （实测踩坑，见 lib 注释）。

## 已对齐语义

- 超时三阶段（options.ts）：`headers` 默认 300_000ms，
  `chunk` 默认 900_000ms，`total` 默认无界；标量 timeout 是
  total 预算，total=0 表示无界，阶段禁用用 `None`（原版
  `false`）；负值报错 `http.timeout is not a valid timeout`。
  headers 阶段等响应头，chunk 阶段等下一块 body，total 是
  全程预算；超时错误带 scope 与 timeout_ms，文案与原版一致
  （`Timed out waiting for response headers` 等）。
- Auth（auth.ts）：apiKey 默认 `authorization: Bearer <key>`，
  其他头（如 Anthropic `x-api-key`）默认无前缀；显式 key
  覆盖已有头；空 key 报 `Missing auth credential: apiKey`，
  `<redacted>` 占位符报原版文案。
- JSON POST（shared.ts）：`content-type: application/json`
  在调用方头之后设置，旧值不能胜出。
- 状态错误（executor.ts）：status>=400 收集 body 后分类；
  message 优先取 body 的 `error.message`/`message`，空 body
  或 HTML 错误页回退 `Provider request failed with HTTP <s>
  (POST <origin+path>)`，其余原文截断 2000 字加省略号；
  problem 分类复用 provider 适配层 classify。
- retry-after（executor.ts）：先 `retry-after-ms`，再
  `retry-after` 秒数或 HTTP 日期；负值钳到 0。
- 可重试性（errors.ts）：`x-should-retry` 头优先；
  rate-limit/internal/incomplete-stream/unknown/network/
  timeout 默认可重试，auth/quota/context-overflow 等不可；
  证书校验失败永不重试（model-retry.ts）。
- 重试节奏（model-retry.ts）：指数 2s 起、每间隔封顶 10s、
  最多 10 次；rate-limit/internal 的 retry-after 抬高间隔，
  本身上限 15 分钟；timeout 重试上限 3 次（常量已导出，
  计数由调用方 loop 维护）。原版带 jitter，这里 `jitter`
  参数默认 1.0 保持确定性，调用方可传随机因子。
- SSE：响应 chunk 增量喂 `Stream` 分帧，payload 完成即
  回调；`stream_openai`（sseWithDone，含 `[DONE]` 收尾与
  无 finish_reason 补收尾）与 `stream_anthropic`（具名事件
  过滤）把 payload 逐步喂协议解析器，事件实时回调，解析
  错误中止流并转成传输错误形状。
- 网络错误：curl 退出码映射原版 code 词表（6→ENOTFOUND、
  7→ECONNREFUSED、56→ECONNRESET、证书类→
  ERR_TLS_CERT_VERIFICATION_FAILED 等），message 取 curl
  stderr 原文。

## 测试

`test/test_provider_transport.ml`（未接入 test/dune，合并时
加进 tests 名单）：本地 fork mock server 验证 OpenAI SSE
分块重组与事件序、Bearer/content-type/body 实际发出、
Anthropic SSE 与 x-api-key、429 分类与 retry-after-ms、
headers 超时 scope、chunk 超时且首 payload 已交付；
另有超时默认值、非法超时、缺失凭据、retry-after 三种
形式、退避表等纯函数断言。

## 差距

- 不跟随重定向（原版 fetch 默认跟随；curl 跟随会把
  x-api-key 等自定义头带到跨域跳转，故暂不跟随，3xx 按
  成功状态返回 body）。
- 无 mTLS client cert（原版 `http.tls`）、无自定义 fetch/
  middleware、无请求体 gzip/zstd 压缩（原版 `http.encoding`）、
  无 http.body overlay 与 query 合并（send.ts 上层职责）。
- 重试 loop 本身（sleep、attempt 计数、unreachable 1 小时
  窗口、RetryScheduled 事件）属 session runner，未在本节；
  本节只提供 delay/retryable 纯函数与常量。
- WebSocket transport（原版 route/transport/websocket*）
  未实现。
- 响应头 rate-limit 明细（x-ratelimit-* / anthropic-
  ratelimit-*）未结构化保留，只保留原始 headers 列表。
- 每请求一个 curl 子进程的启动开销未与原版 fetch 做
  对照测量。

## 常驻 Bun fetch host（池化）

- 单个常驻 `bun -e` host 多路复用全部 provider 请求，替代
  每请求 spawn 一次 Bun（实测本地 mock：10 请求 pooled 约
  11ms vs spawn 约 550ms；host RSS 约 23MB，测试进程合计
  约 30MB，远低于 1G 红线）。fetch 本体与单次 host 完全
  一致，免费模型 Bun TLS 指纹路径不变。
- 帧协议：OCaml→host 为 JSON meta 行（id/url/method/headers/
  body_len）+ 原始 body，取消帧 `{"id":N,"cancel":true}`；
  host→OCaml 为 head/chunk/end/error JSON 行，chunk 带长度
  前缀原始字节。reader 线程按 id 分发到 per-request 队列，
  响应状态机与 spawn 引擎共享。
- 内存有界：最多 8 个并发 pooled 请求（超出回退单次
  spawn），per-request 队列上限 4MB 后 reader 背压。
- 崩溃恢复：host 死亡后下个请求自动重启；head 帧之前死亡
  的请求透明回退单次 spawn 重放，head 之后死亡返回 network
  错误由调用方重试；fetch 级错误不重放。超时/解析错误发
  cancel 帧 abort，不杀 host。`OPENCODE_BUN_HOST=0` 关闭
  池化回到每请求 spawn。
- 测试 `test/test_bunhost.ml`：并发 6 请求交错不串、429
  分类、超时取消后 host 存活、idle/mid-stream/pre-head
  kill 恢复与回退、崩溃脚本回退、RSS 与延迟对比。
