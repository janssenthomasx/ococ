# 去 Bun+JS：OCaml fetch 可行性研究（2026-12-17）

目标：工具调用与 provider 请求全 OCaml，去掉 Bun fetch host。
障碍：opencode free 网关按 TLS 指纹判限流，curl/Node 得
FreeUsageLimitError，Bun fetch 才通（provider_transport.ml
注释，replay 实证）。红线：总 RSS <1G、低配、glibc 2.31、
轻量快速。本线只研究+原型，未动主 transport。

## Bun fetch 指纹实测（Bun 1.4.4，本地录制 server）

ClientHello record 1500 字节。BoringSSL 形状（Chrome 系）：

- version 771，ciphers 17 个：
  4865-4866-4867-49195-49199-49196-49200-52393-52392-49161-
  49171-49162-49172-156-157-47-53（TLS1.3 三件套 AES128/
  AES256/CHACHA 顺序，尾部带 AES128-SHA/AES256-SHA 老套件）
- extensions 13 个，顺序：
  0(SNI) 23(extended_master_secret) 65281(renegotiation_info)
  10(groups) 11(ec_point) 35(session_ticket) 16(ALPN)
  5(status_request/OCSP) 13(sigalgs) 18(SCT) 51(key_share)
  45(psk_modes) 43(supported_versions)
- groups：4588(X25519MLKEM768) 29(X25519) 23(P-256) 24(P-384)
- key_share：4588（1216B = ML-KEM-768 封装公钥 1184 + X25519
  32）+ 29（32B）——record 大主要来自 ML-KEM share
- sigalgs 11 个：1027 2052 1025 1283 2053 1281 2054 1537
  2055 1539 513（ecdsa_sha1 在尾）
- ALPN：**只有 http/1.1，无 h2**——不需要 HTTP/2 指纹
  （SETTINGS/帧序）复刻，这是最大好消息
- ec_point [0]，psk_modes [1]，supported_versions [772,771]
- JA3 md5 1523504b38f0fae0d881d4b6554aac1b（含 SNI ext 0；
  test_fingerprint.ml 旧记录不含 ext 0，其余一致）

HTTP 层（plain HTTP 录制）：header 顺序为调用方头原样
（Authorization/Content-Type 大小写保留）→ Connection:
keep-alive → User-Agent: Bun/1.4.4 → Accept: */* → Host →
Accept-Encoding: gzip, deflate, br, zstd → Content-Length。
OCaml 侧逐字复刻无难度（现 transport 已组装同样的头，
只需顺序/大小写对齐；UA 版本号跟随目标 Bun 版本）。

## 指纹 diff 表

| 项 | Bun | curl/OpenSSL 默认 | OpenSSL 调优后 | 纯 OCaml 构造 |
|---|---|---|---|---|
| ciphers | 17 上表 | 31，顺序不同，尾 SCSV | 17+SCSV 255，顺序一致 | 一致 |
| extensions 顺序 | 0,23,65281,10,11,35,16,5,13,18,51,45,43 | 0,11,10,16,22,23,49,13,43,45,51,21 | 0,11,10,35,16,22,23,13,43,45,51 | 一致 |
| 缺/多 ext | — | 缺 65281,5,18,35；多 22,49,21 | 缺 65281,5,18；多 22 | 一致 |
| groups | 4588,29,23,24 | 29,23,30,25,24,256-260 | 29,23,24（3.0 无 MLKEM） | 一致（构造） |
| key_share | 4588+29 | 29 | 29 | 一致（构造） |
| sigalgs | 11 上表 | 20 | 可配（未验全序） | 一致 |
| ALPN | http/1.1 | h2,http/1.1 | http/1.1 | 一致 |
| ec_point | [0] | [0,1,2] | [0,1,2]（不可配） | 一致 |
| record 长 | 1500 | 517 | 286 | 1500 |

OpenSSL 调优命令（ciphersuites/cipher/groups/alpn 全配）后
cipher 序已与 Bun 一致，但 extension 顺序/集合、ec_point、
MLKEM group 是 OpenSSL 公共 API 改不了的（扩展顺序写死在
库里，3.0.13 无 X25519MLKEM768；3.5+ 才有 MLKEM）。
JA4 对 cipher/extension 排序后比较，调优 OpenSSL 与 Bun
的差异收窄为：extension 集合（缺 65281,5,18 多 22）、
cipher 数 18 vs 17（SCSV）、groups 缺 4588。网关判到
哪一层未知——JA3 精确匹配则 OpenSSL 路线必死，JA4/宽松
判则可能过。**这是路线图第一步要实测的**（iceman free
模型一次探测即可，主线安排；本线未烧配额）。

## 候选栈结论

1. **纯 OCaml TLS（ocaml-tls fork + 自研 ClientHello）**：
   唯一能逐项复刻指纹的路线。原型已证 wire 形状可构造
   （test_ocamlfetch.ml：纯 OCaml 拼 ClientHello，record
   1500B 与 Bun 逐字节同长，JA3 一致）。剩余真工作：
   - X25519MLKEM768 密钥交换：ML-KEM-768 封装/解封装
     实现（mirage-crypto 无 ML-KEM；需新写或绑 C 实现，
     bear 的 ASM/密码学配合点）
   - TLS 1.3 key schedule + record 层（AES-GCM/CHACHA，
     mirage-crypto 有原语）+ TLS 1.2 ECDHE 回退
   - 证书校验（x509 + ca-certs，OCSP/SCT 扩展只发不验
     即可与 Bun 形状一致）
   - 依赖体积：tls+x509+mirage-crypto 链约数 MB 代码，
     RSS 增量远低于 1G 红线；但与"不内嵌依赖"冲突，
     需用户拍板（vendoring 纯 OCaml 源码进仓库可控）
   - 性能：纯 OCaml AES-GCM/CHACHA 对 SSE 流足够
     （KB/s 级），大 body 上传需实测
2. **OpenSSL C stub 自绑**：系统 libssl 动态链接，体积
   增量小、glibc 2.31 系统自带 1.1.1（无 TLS1.3 MLKEM、
   cipher 序可配）。指纹只能接近不能复刻（见 diff 表）。
   若网关宽松判，这是最快路线；精确判则白做——先探测。
3. **mbedTLS**：系统有 2.28（无 TLS1.3 完整/MLKEM），
   extension 顺序同样写死，淘汰。
4. **内嵌 BoringSSL**：指纹天然一致，但体积（数 MB）+
   构建复杂度 + 与轻量定位冲突，淘汰（除非前两条全死）。

## 路线图

1. **探测网关判别层**（主线+iceman）：调优 OpenSSL 形状
   发一次 free 请求。过 → 路线 2 快速落地；429 → 路线 1。
2. 路线 2 落地：C stub 绑 libssl，配置 cipher/groups/
   sigalgs/ALPN/header 序，transport 加 ocamlfetch engine，
   Bun 保留为 fallback 一版后移除。
3. 路线 1 落地：vendoring ocaml-tls 精简版（只留 client
   TLS1.3+1.2），ML-KEM 实现（bear 配合），证书校验，
   与 Bun 逐字节 diff ClientHello 后切换，Bun fallback
   保留一版。
4. 工具调用层（codemode/plugin JS host）是另一战场：
   去 Bun+JS 全量还包括插件运行时，与 fetch 独立排期。

## 需要 bear 的具体问题

- ML-KEM-768 纯 OCaml/ASM 实现：封装/解封装性能与
  常量时间要求（客户端只需 encapsulate + 混合 X25519
  的 combiner 顺序确认）
- mirage-crypto AES-GCM/CHACHA 在低配 x86（无 AES-NI
  老机器）的吞吐，是否需要 ASM 路径
- X25519 纯 OCaml 实现的侧信道/常量时间审查
- 若走 OpenSSL stub：libssl 1.1.1（glibc 2.31 系统）
  与 3.x 的 ABI/行为差异清单

## 风险

- 网关指纹判别可能随 Bun 版本漂移（MLKEM share 是
  近版本才有的）；复刻需跟随目标版本定期重抓
- UA/Accept-Encoding 等 HTTP 层细节若网关也判，OCaml
  侧已可逐字对齐，风险低
- 纯 OCaml TLS 是安全敏感代码，证书校验写错比指纹
  不过更危险；vendoring 上游 tls 库比自研稳妥
