# sqdebug：sqrequest 网关 429 排查（2026-12-17）

lion 实测：InstaBox 上 `OPENCODE_TRANSPORT=sqrequest` + iceman-free
全配套请求得 Free usage limit 429，同机同时刻 Bun transport 成功。
本地录制 server 对两条路径发同一 meta（provider_transport
fetch_meta 形状：Authorization/x-opencode-*/User-Agent
opencode/latest/2.5.1/opencode/b3/traceparent/content-type + JSON
body），抓原始 TCP chunk、TLS record、解密后 HTTP，逐字节 diff。
真实 iceman 复测由 lion 在 InstaBox 做，本线未发真实请求。

## 修复前 diff 清单（全部已修）

### HTTP 层（最大嫌疑）

sqrequest 把调用方 `User-Agent: opencode/latest/2.5.1/opencode`
丢弃、换成 `User-Agent: Bun/1.4.4`，caller headers 原序原大小写
发送。Bun fetch 实际行为（录制实证）：

- caller headers 规范化已知名字大小写（content-type →
  Content-Type、authorization → Authorization 等约 50 个；
  x-opencode-* 等未知头保留原大小写）；
- 大小写不敏感合并重复头（", " 连接）；
- 按发出名字节序 ASCII 排序（Title-Case 已知头在小写自定义头
  之前，x-opencode-* 内部字母序）；
- set-cookie 排在排序块之后；
- caller transfer-encoding 直接丢弃（forbidden header）；
- 合成尾 Connection → User-Agent → Accept → Host →
  Accept-Encoding → Content-Length，每项仅 caller 未提供时才
  发——caller UA 在时不发 Bun UA，caller Accept 在时不发 */*。

sqrequest `build_request` 已按此模型重写。

### TLS 层

- ClientHello record legacy version：Bun `0x0301`，sq 原
  `0x0303`。CH 本体 mask random/session_id/key_share 值后
  diff 本来就是 0（extension 序/内容、GREASE 无、
  supported_versions [772,771]、key_share 4588(1216)+29(32)
  顺序长度全一致；bear shaped_profile preset "bun" 最新
  bear-ocaml-asm 1898f1f 与此一致）。
- CCS 时机：Bun 不在 ClientHello 后发，CCS 与 Finished +
  首个 application record 同一 flight/同一 write（chunk
  1500 | 807）。sq 原 CH 后立即 CCS、Finished 单独、
  request 单独。已改为 CCS+Finished 暂存、与首个 app write
  合并一次写出；大 body 全部 record 一次 write（record
  16384 分片不变，与 Bun 一致）。
- close_notify：Bun 不发，plain FIN；sq 原发 close_notify
  record。已去掉。

### 排除项

- PSK/session resumption：Bun fetch 同进程二次连接（server
  关连接强制新握手）ClientHello 仍无 pre_shared_key ext 41、
  与首次逐项一致；且 replica Bun 路径是每请求 spawn，
  本来无 resumption。bear preset 缺口 no PSK 与 Bun 实际
  一致，不是判别点。TLS1.2 advertise-only 同理（网关
  TLS1.3）。
- session ticket/KeyUpdate：client 侧无可见差异（忽略
  ticket、KeyUpdate 按 RFC ack）。
- body/meta 传递：同一 meta+body，body 逐字节一致，
  x-opencode-*/authorization/affinity 头值无丢改（只有
  顺序/大小写/UA 问题，见上）。
- record 分片：Finished 69B、app record 16401 上限，
  两边一致。

## 修复后验收（本地 diff 清零）

同一 meta、HTTP 与 HTTPS、大 body（200KB）三组：

- 解密 HTTP 请求逐字节一致（端口归一后）；
- masked ClientHello diff 0 字节，record version 0x0301；
- record 序列一致：22(1495) 20(1) 23(69) 23(722)，
  无 close_notify；
- TCP chunk 一致：1500 | 807（大 body record 序列一致，
  chunk 边界为内核分段、两边同为 64K 级）；
- header 探针矩阵（canon 全表、combo none/ua/accept/conn/
  ae/host、misc get/dup/empty、probe 全套）Bun vs sqrequest
  全部 identical。

剩余未知：若 InstaBox 复测仍 429，判别点不在上述 wire 形状，
下一步查连接层（IP 家族/连接复用时序/companion 请求顺序与
间隔）或网关对 ML-KEM ek 值的校验。真实复测由 lion 做。

注：test_sqhttp（未注册）在本分支修复前后均 hang（stash 对照
实证），与本线改动无关；test_sqinteg、test_provider_transport
通过。
