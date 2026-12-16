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

## Status (2026-12-17, batches 1–10 + audit/gap/wiring batches integrated)

- 116 library modules, 117 tests, all passing (`dune runtest --force`);
  conformance vs the original binary 73/73 byte-identical
  (stdout+stderr+exit code), and all 46 help entries diffed identical.
- CLI: every command executes for real (no stubs) — root TUI, `run`,
  `mini`, `acp`, `api` (incl. streaming), `auth` login/logout/export/
  import/switch, `login`, `mcp` (+ auth/logout), `plugin`
  add/check/update/remove, `models`, `stats`, `session`, `machine`
  add/list/remove/update, `pair` (QR), `reload`, `service`, `serve`,
  `upgrade`/`uninstall`, shell completions (bash/zsh/fish/powershell,
  byte-identical scripts).
- Core: paths/config discovery, JSONC load/merge, session/message
  model, SQLite persistence with all 78 migrations ported (old DBs
  upgrade in place, legacy auth.json imported), permission engine,
  shell-command analysis, agents, instructions/skills, compaction,
  goal state machine, worktree/workspace subsystem, identity
  (OIDC + command) sign-in.
- Providers: OpenAI Chat/Responses, Anthropic Messages, Gemini,
  Bedrock Converse + Vertex, plus 22 core provider plugins and
  Meta/Cohere/Mistral/ZAI/Venice/Alibaba/Google Interactions/xAI
  adapters with ported unit tests; media routes; models.dev catalog
  fetch/cache plus a bundled offline snapshot (332 providers /
  10557 models); system prompts byte-identical to the original's
  10 prompt files; companion request headers/body audited against
  the original (see `docs/FREE-AUDIT-*.md`).
- Auth: `/connect` core (integration list, account management,
  method select, OAuth polling, console device OAuth) and OAuth
  executors for copilot/xai/openai/gitlab/poe/snowflake/chatgpt/
  google/litellm/digitalocean plus refresh/revoke wired into the
  runner and `auth logout`.
- Tools: read/glob/grep/edit/write/patch/shell, webfetch (full
  html-markdown port)/websearch, subagent/question/todowrite,
  skill, image resize normalization, codemode `execute` (JS host,
  search, repl persistence, jobs, agents) registered in the tool
  loop; multi-step runner shared by run/TUI/ACP.
- Server: 217 protocol routes with handlers (incl. pair/connect,
  machine, location-scoped lists seeded with real data), SSE event
  stream, service lifecycle. MCP stdio + remote HTTP/OAuth. Plugin
  hooks, JS plugin host (promise + Effect forms, reverse RPC,
  generation activation/restart, transform editors). ACP stdio
  JSON-RPC.
- TUI: notty backend, shell layout, message/markdown/diff, 39 slash
  commands incl. singular aliases (`/model` `/agent` `/session`
  `/theme` `/q` `/quit` `/connect`), dialogs (help/settings/status/
  debug/usage/mcp/variant/skill/rename) with side effects wired,
  sidebar/tabs/composer, input editing, 35 builtin themes, live
  turn. Mini: live turn, streaming scrollback, queue, blockers.
- Original unit tests ported in part (session/permission/ai-core/
  tool/tui/provider/server/config groups).
- Release packaging aligned with the original installer shape
  (see `docs/RELEASE.md`). Bench vs original: `docs/BENCH.md`.

Known gaps are summarized in `docs/ALIGNMENT.md`. The replica is
not yet complete; official free-model inference is the success
criterion and is tested only after the remaining gaps close.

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
- [x] Batch 10 + audit: completions byte-identical, mini/plugin/TUI/
  server wiring, conformance 73/73; free-request audit (headers,
  body, catalog companion requests, system prompts verbatim);
  provider plugins (22 core + Meta/Cohere/Mistral/ZAI/Venice/
  Alibaba/Google/xAI, media routes)
- [x] Unit-test port + slash registry: original test groups ported;
  39 slash commands with singular aliases; `/connect` core
- [x] CLI execution: auth/mcp/plugin/machine/upgrade/uninstall/api/
  reload/pair real execution, stub count zero
- [x] Gap batch: patch tool, bundled catalog snapshot, 78/78
  migrations, OAuth executors, pair QR + api streaming, shell
  analysis, webfetch depth, image resizer
- [x] Gap batch 2: identity OIDC/command, OAuth refresh/revoke,
  TUI dialogs, server gap handlers (217 routes), plugin Effect +
  reverse RPC + generation, codemode semantics, goal, worktree
- [x] Wiring batch: codemode executor, goal/identity/refresh/
  worktree wiring, TUI dialog side effects, server list real data,
  plugin transform editors
