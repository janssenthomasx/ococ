# sqprobe：free 网关判别层探测（2026-12-17）

0.1.13 去 Bun 第一步：判定 opencode free 网关判 TLS 指纹到
哪一层，决定 sqrequest 走 OpenSSL stub 还是纯构造
ClientHello + TLS 1.3。背景指纹数据见 gap29-ocamlfetch 的
docs/OCAML-FETCH.md；bear ocaml-sci（bear-ocaml-asm 2894ee5）
shaped_profile 已有 preset "bun" 描述层、ja3ja4 纯函数、
mlkem.ml。

## 本地对照（Bun 1.4.4 vs 调优 OpenSSL 3.0.13）

本地录制 server 抓 ClientHello（SNI=localhost）：

- Bun：record 1500B，ciphers 17，ext
  0,23,65281,10,11,35,16,5,13,18,51,45,43，groups
  4588,29,23,24，JA3 md5 1523504b38f0fae0d881d4b6554aac1b
  （与 OCAML-FETCH 记录一致）
- 调优 OpenSSL（ciphersuites/cipher/groups/sigalgs/alpn 全配
  Bun 形状）：record 264B，ciphers 17+SCSV(255) 顺序一致，
  ext 0,11,10,35,16,22,23,13,43,45,51（缺 65281,5,18，
  多 22，顺序不同），groups 29,23,24（无 MLKEM 4588），
  sigalgs 缺 ed25519(2055) 与 rsa_sha1(513)，
  JA3 md5 f1cc7311faa89d186df29005b4f4f5a4

## 网关探测（一次，iceman-free）

调优 OpenSSL 形状发真实请求：POST
https://opencode.ai/inference/openai/v1/chat/completions，
model=iceman-free，stream=true，max_tokens=64，复刻 companion
headers（Authorization: Bearer public、x-opencode-session-id、
x-session-affinity、X-Session-Id、User-Agent
opencode/latest/2.5.1/opencode、x-opencode-project: global、
x-opencode-session、x-opencode-client、Connection/Accept/Host/
Accept-Encoding 按 Bun HTTP 层顺序）。

结果：**HTTP 429 FreeUsageLimitError**（Retry-After 4159，
server-timing gateway;dur=0，网关层即时拒绝）。

结论：调优 OpenSSL 的接近形状过不了。sqrequest 必须纯构造
ClientHello（extension 序/集合、MLKEM key_share、ec_point
逐项复刻）+ 自有 TLS 1.3 握手/record 层，bear mlkem.ml
是关键件；OpenSSL stub 路线放弃。

注：本机 egress IP 此前有 free 配额耗尽记录（ember），本次
按任务约束只发一次、未做 Bun 对照组；429 与指纹判别结论
一致，但 IP 配额是已知混杂因素。InstaBox 上用 sqrequest
原型 + iceman 复测时可排除（该 IP 其他 free 模型可用）。

## 纯 OCaml ClientHello 逐字节 diff

test/test_sqprobe.ml 纯构造（SNI=localhost）对 Bun 捕获：
record 同为 1500B，mask random/session_id/key_share 值后
**diff 0 字节**。过程中修正一处原型错误：status_request
(ext 5) body 应为 01 0000 0000（原 vec16 包装错位 3 字节）。
JA3 与 Bun 一致。剩余真工作：ML-KEM-768+X25519 混合密钥
交换、TLS 1.3 key schedule/record、证书校验、HTTP/1.1
流式——即 sqrequest 本体。
