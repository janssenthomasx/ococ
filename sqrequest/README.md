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
are drained streaming, never buffered.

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

- HTTP/1.1 plain: done. Streaming, chunked, redirects, all four
  content-encodings, host multiplexing + cancel, error frames:
  tested against a local server (test/test_sqhttp.ml plus a
  25-case local harness: 8MB bodies per encoding, drip-feed
  first-byte, concurrent ids, cancel, conn-refused error frame).
- HTTPS: `Tls.connect` interface in sqrequest.ml, not yet
  implemented — fails loudly, never downgrades. This is where
  bear's shaped_profile (Bun ClientHello/JA3 shape, ALPN http/1.1
  only), mlkem (X25519MLKEM768) and the record layer plug in.
- Size/RSS (measured 2026-12-17): 1.10MB stripped PIE;
  host idle RSS 3.2MB, 5.5MB after serving a 16MB gzip body;
  one-shot peak ~12MB on the same body. Bun fetch host was
  ~25.6MB max RSS plus bun itself (~90MB) installed.
- glibc: 2.31 floor via the same shims as the main binary
  (sq_stubs.c, lib/pty_stubs.c precedent); build.sh links
  DT_NEEDED libdl/libpthread/libutil and fails the build if any
  GLIBC_ symbol above 2.31 remains. Measured max: GLIBC_2.29.
  DT_NEEDED is only libdl/libpthread/libutil/libm/libc.

## Build

```sh
sqrequest/build.sh   # -> sqrequest/sqrequest (stripped, glibc-checked)
```
