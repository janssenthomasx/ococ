# ocaml-opencode

OCaml 4.14.1 reimplementation of opencode: a 1:1 semantic replica.
Everything user-visible mirrors opencode itself — commands, flags,
defaults, config paths/format, provider/model naming, session/message
model, streaming protocol, tool names/schemas, TUI/mini layout,
keybindings and themes. No invented interface. See
`docs/ALIGNMENT.md` for the alignment target (opencode v2.5.1,
source HEAD 8db90e87) and current status.

The original opencode source is shallow-cloned next door at
`../opencode` and read as plain text only for alignment; it is never
compiled or run. The installed original binary (v2.5.1) is used only
for behavior comparison (`--help`, `debug paths`, conformance diffs).

## Status (2026-12-16, batches 1–9 integrated)

- 72 library modules, 64 tests, all passing (`dune runtest --force`).
- CLI command surface wired: root TUI, `run`, `mini`, `acp`, `auth`,
  `models`, `session`, `mcp`, `plugin`, `stats`, `debug`, `service`,
  `serve`, `upgrade`/`uninstall` logic.
- Core: global paths/config discovery, JSONC config load/merge,
  session/message model, SQLite persistence (system sqlite3 CLI) with
  migration-journal check, permission engine, agent system,
  instructions/skills discovery, context compaction.
- Providers: OpenAI Chat, Anthropic Messages, OpenAI Responses,
  Gemini, Bedrock Converse (SigV4 + event-stream), Vertex routing;
  curl transport with aligned timeouts/retry; catalog fetch/cache
  (models.dev) and the official opencode free-model path wired into
  the CLI (public-key injection, free-model filtering, default model
  selection, companion request headers).
- Tools: read/glob/grep/edit/write/shell, webfetch/websearch,
  subagent/question/todowrite, skill; tool loop with permission
  wiring; multi-step runner shared by run/TUI/ACP.
- Server: HTTP skeleton, core handlers, SSE event stream, service
  lifecycle. MCP stdio + remote HTTP/OAuth. Plugin config/hooks plus
  a JS plugin host subprocess. ACP stdio JSON-RPC server.
- TUI: notty rendering/input backend, shell layout, message/markdown/
  diff rendering, command palette and select dialogs, sidebar/session
  tabs/composer, prompt input editing, 35 builtin themes, integrated
  live turn. Mini: live turn with streaming scrollback, queue and
  permission/form blockers.
- Release packaging: `release/build.sh` + `release/install.sh`
  aligned with the original installer shape (see `docs/RELEASE.md`).
- Conformance vs the original binary: 46/73 cases byte-identical
  (stdout+stderr+exit code); the 27 differences are listed in
  `docs/CONFORMANCE.md`.
- Bench vs original: see `docs/BENCH.md` (`bench/compare.sh`).

Known gaps are tracked per section in `docs/` and summarized in
`docs/ALIGNMENT.md`. The replica is not yet complete.

## Toolchain (local)

- OCaml 4.14.1 (opam switch `lion-4.14.1`)
- dune 3.25.0
- notty 0.2.3 (TUI rendering/input backend only; observable UI
  semantics stay opencode's)

## Build and test

```sh
export OPAMROOT="$HOME/workspace/lion-relay/opam-root"
export PATH="$HOME/workspace/lion-relay/bin:$PATH"
eval "$(opam env --switch=lion-4.14.1)"
dune build
dune runtest
./_build/default/bin/main.exe --help
```

## Segments

Work proceeds in batches of 8 parallel section lines, integrated
serially: each section is implemented against the original source or
binary, tested, committed locally, pushed per completed batch, and
reported; then the next batch opens automatically.

- [x] Foundation: scaffold, pricing, session loop, CLI surface,
  1:1 alignment spec
- [x] Batch 1: paths/config, session schema, model/auth, read tool,
  TUI shell
- [x] Batch 2: protocol, permission, config parse, session store,
  run streaming, search tools, mini, TUI theme
- [x] Batch 3: notty spike, HTTP server, provider adapters,
  auth/models, session command, TUI dialogs, edit/shell tools
- [x] Batch 4: config load, notty adapter, server handlers, agents,
  bench, run wiring, SQLite store, tool loop
- [x] Batch 5: plugins, MCP client, mini service, models catalog,
  TUI messages, service lifecycle, provider transport, CLI wiring
- [x] Batch 6: session runner, TUI live, instructions/skills,
  subagent tools, ACP, web tools, compaction, stats/debug
- [x] Batch 7: server SSE, auth login, SQLite wiring, TUI sidebar,
  free models, CLI wiring 2, TUI input, runner provider
- [x] Batch 8: CLI wiring 3, Responses/Gemini/Bedrock adapters,
  MCP remote, JS plugin host, TUI themes, release packaging
- [x] Batch 9: live-run stdin fix, catalog fetch, multi-step runner,
  protocol routing, OAuth refresh, TUI integration, mini live,
  conformance harness; free-model catalog wiring into CLI
