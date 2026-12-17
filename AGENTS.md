# AGENTS.md — opencode-fast (OCaml replica)

## Direction (user, 2026-12-17)
- Lightweight and fast, mainly for low-spec machines. Memory is the top
  priority: total RSS must never exceed 1G.
- 1:1 semantic replica of opencode v2.5.1. Do not chase upstream 2.6.x;
  adopt only bug-class fixes. No original design.
- **0.1.13 goal: remove Bun completely.** The system must not need Bun
  (or Node/JS) installed. Tool calls are written in OCaml.
- The Bun fetch transport is replaced by **sqrequest**: an independent
  standalone request program, OCaml first (user: direct OCaml if
  possible); SA (Safe ASM, bear's ocaml-sci, branch bear-ocaml-asm)
  only where ASM/crypto hot paths actually need it. It reproduces
  Bun's TLS/HTTP request shape
  (ClientHello/JA3, header order) so opencode's free-model gateway
  accepts it. Code volume is not a concern; correctness and RSS are.
- lion leads; bear cooperates (ocaml-sci / SA / ASM / crypto). Always
  take bear's latest ocaml-sci before starting sqrequest work.
- Test free-model inference with the iceman free model (never
  big-pickle). Backup branch `backup-pre-bunhost` before transport work.
- Full `dune runtest` runs on GitHub Actions, not locally (local machine
  is weak). Locally run only the tests your change touches.

## Tool-call language
- Agent tool calls and any generated helper code in this project are
  OCaml (`.ml`), not JavaScript/TypeScript. Do not add new JS.
- Existing JS hosts (plugin/codemode) are legacy to be removed, not
  extended.

## Build
```bash
export OPAMROOT="$HOME/workspace/lion-relay/opam-root"
export PATH="$HOME/workspace/lion-relay/opam-root/lion-4.14.1/bin:$PATH"
dune build bin/main.exe
```
- glibc floor 2.31 (Ubuntu 20.04 / Debian 11), release stripped, PIE kept.
- Never write credentials (API keys, tokens) into the repo, docs, or chat.
