# sqrequest

Standalone request program replacing the Bun fetch host (0.1.13 goal:
no Bun/Node installed on the system). Written in OCaml; SA (bear's
ocaml-sci) is reserved for crypto/ASM hot paths only if profiling
shows a need — bear's mlkem/shaped_profile/chacha components are
OCaml themselves.

## Modes (frame contracts in lib/sqrequest.ml, aligned with the
resident Bun fetch host, gap29-bunhost)

- Host mode (no arguments): resident, multiplexed, one thread per
  request.
  - stdin: `{"id":N,"url":..,"method":..,"headers":{..},
    "body_len":M}\n<M raw body bytes>`, or a cancel frame
    `{"id":N,"cancel":true}\n`
  - stdout: `{"id":N,"type":"head","status":S,"statusText":..,
    "headers":[[k,v],..]}\n`,
    `{"id":N,"type":"chunk","len":M}\n<M raw bytes>`,
    `{"id":N,"type":"end"}\n`, or
    `{"id":N,"type":"error","message":..,"code":..}\n`
  - A cancelled request emits no end/error frame (Bun host abort
    semantics); the socket is shut down to unblock its reader.
- One-shot mode (`--curl-compat`): one meta JSON line
  `{"url":..,"method":..,"headers":{..}}` + raw body to EOF on
  stdin; `HTTP/1.1 <status> <text>\r\n` + headers + `\r\n` + body
  streamed on stdout; stderr + exit 1 on transport error. This is
  what Provider_transport spawns today.

Request header order reproduces Bun fetch: caller headers, then
Connection / User-Agent: Bun/1.4.4 / Accept / Host /
Accept-Encoding / Content-Length. Redirects follow fetch semantics
(301/302/303 -> GET, 307/308 preserve), max 20; redirect bodies
are drained streaming, never buffered. Authorization is stripped
on cross-origin redirect hops (kept same-origin), and a non-empty
GET/HEAD body is rejected, as fetch does. The proxy environment
is honored per fetch hop like Bun: http_proxy/https_proxy/
all_proxy (either case, ALL as fallback, non-http(s) values such
as socks5:// ignored), no_proxy/NO_PROXY bypass (suffix, IP,
CIDR, :port, *), absolute-form for http targets, CONNECT tunnel
for https targets (non-2xx fails with ERR_PROXY_TUNNEL), https
proxies included. The WebSocket mode does not read the proxy
environment, matching Bun.

## Streaming + decompression contract

Response bodies stream in bounded chunks (64KB) from socket to
stdout/frames; nothing buffers a whole response. Decompression
happens **inside sqrequest**, because that is the Bun fetch
contract the caller transport is built on: fetch decompresses
transparently (verified against Bun 1.4.4: body decoded,
content-encoding/content-length headers retained verbatim), and
the curl engine never advertises Accept-Encoding, so no caller
code decompresses. Since sqrequest advertises Bun's exact
`Accept-Encoding: gzip, deflate, br, zstd`, it must decode all
four:

- gzip/deflate: pure-OCaml streaming inflate in sqrequest.ml
  (stored/fixed/dynamic Huffman, gzip multi-member + CRC/size
  verification, zlib-wrapped and raw deflate). No library
  dependency.
- br/zstd: dlopen of system `libbrotlidec.so.1` / `libzstd.so.1`
  in sq_stubs.c, loaded only when a server sends those encodings
  (no DT_NEEDED, so the binary starts on a minimal glibc 2.31
  system without them; that request then fails loudly). Both
  libraries are in Ubuntu 20.04/Debian 11 main and normally
  present (libbrotli1 / libzstd1).
- Stacked encodings (`Content-Encoding: br, gzip`) decode in
  reverse order, streaming through pipe-bridged decoder sources.

## Status

- HTTP/1.1 plain: done, end-to-end tested against a local server
  (POST echo, chunked response, 307 redirect preserving body).
- HTTPS: pure-OCaml TLS client in sq_tls.ml (TLS 1.3 primary,
  TLS 1.2 ECDHE+AEAD fallback when the server does not negotiate
  1.3; CBC/static-RSA suites rejected explicitly) with Bun's
  ClientHello shape (17 ciphers, extension order, groups
  4588/29/23/24, X25519MLKEM768 + X25519 key shares, ALPN
  http/1.1 only), HelloRetryRequest, AES-GCM/ChaCha20-Poly1305
  records, KeyUpdate, strict certificate verification (system CA
  bundle, serverAuth EKU, SAN hostname, CertificateVerify).
  Crypto/X.509 primitives are bear's ocaml-sci components vendored
  as bear_mlkem/bear_chacha/bear_tls_server (bear-ocaml-asm
  2894ee5; server-chain exports added locally, marked [sqrequest]).
  `SQREQUEST_CA_FILE` / `SSL_CERT_FILE` override the CA bundle
  (for local test CAs); there is no insecure mode. Verified
  end-to-end against openssl s_server (RSA + ECDSA leaves, all
  three TLS 1.3 ciphers, forced P-256 HRR, wrong-CA rejection;
  TLS 1.2 ECDHE-RSA/ECDSA AES-GCM/ChaCha20 over X25519/P-256/P-384
  via s_server -tls1_2, test/test_tls12.ml)
  and a local HTTPS POST echo. MLKEM hybrid agree path is not yet
  exercised against a live MLKEM server (local OpenSSL 3.0 has
  none; the free-model gateway is the real test). PSK session
  resumption (psk_dhe_ke, no early data): NewSessionTickets are
  kept in a bounded in-process store (64 hosts x 4 tickets,
  single-use, lifetime-capped) keyed by host:port, so the second
  connection inside the resident host process resumes with
  pre_shared_key as the last ClientHello extension and a binder
  over the truncated hello (HRR prefix included). The first
  ClientHello is unchanged (Bun does not resume); a resumed
  handshake sends no certificate and skips chain verification
  (PSK authenticates the previously verified server).
  SQREQUEST_PSK=0 disables storing/offering tickets. Verified
  against a local OpenSSL (python ssl) ticket server: conn 1
  full, conn 2+ session_reused, incl. forced P-256 HRR and
  SHA384 cipher; test/test_tls1.ml (pending registration).
- Size/RSS (measured 2026-12-17): 1.63MB stripped PIE with TLS;
  ~11MB max RSS on an HTTPS request.
  Bun fetch host same test: ~25.6MB max RSS, plus bun itself
  must be installed (~90MB) — sqrequest removes that.
  SA-compiled hello-world for comparison: 23KB, but SA's
  sa_io_read is broken on pipe stdin (recvfrom syscall) and
  string/JSON handling would all be hand-rolled byte loops.
- glibc: 2.31 floor shims in sq_stubs.c (same precedent as
  lib/pty_stubs.c); release/build.sh objdump-checks both
  binaries and fails above GLIBC_2.31.

## Build

```sh
sqrequest/build.sh   # -> sqrequest/sqrequest (stripped, glibc-checked)
```
