# ocaml-opencode

English | [简体中文](README_CN.md)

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

## Performance vs official opencode

![Performance chart](docs/assets/perf-en.svg)

Two data sources, labelled honestly: **WSL** = user-measured on
Windows WSL (ococ 0.1.16 vs official v2.6.3, same machine and
working directory, 2026-12-18); **local** = same-machine,
same-method release-binary measurements (ococ 0.1.18 vs official
v2.5.1, reproduce with `python3 bench/perf.py`, method and
caveats in `docs/BENCH.md`, charts via `python3 bench/charts.py`).

### WSL measured (user, 2026-12-18)

| Metric | ococ | Official v2.6.3 | Result |
|---|---:|---:|---|
| Binary size | 21 MB (21,658,696 B) | 258 MB (269,670,576 B) | 12.4x smaller |
| Cold start `--version` / `--help` | 0.00–0.01 s | 0.06–0.07 s | ~6x faster |
| Memory, fresh start | ~73 MB | frontend 199 MB + backend 330–356 MB | ~7x less |
| Memory after 1h18m of real work | 254 MB (PSS 246 MB) | 185 + 348 = 533 MB | 2.1x less |
| Memory peak | 248 MB | backend peak 530 MB | 2.1x less |
| Processes | 1 main (+ sqrequest 9.6 MB) | 2 resident (frontend + serve backend) + pty daemon | no resident backend |
| Idle CPU (3 s sample) | 5.3% (one core) | 0.3% + 1.0% = 1.3% | **official wins, quieter idle** |
| Install dir | 21 MB in ~/.local/bin | ~/.opencode 316 MB (258 MB binary + 59 MB node_modules) | 15x smaller |
| Shared data dir | ~/.local/share/opencode 302 MB | same directory shared | tie, not counted |

Memory grows with long sessions (73 MB fresh → 254 MB after
1h18m of heavy work); even then it is under half of official
frontend+backend, and closing the window releases everything,
while the official backend stays resident.

### Local measured (2026-12-18, ococ 0.1.18 vs official v2.5.1)

| Metric | ococ 0.1.18 | Official v2.5.1 | Ratio |
|---|---:|---:|---|
| Binary size | 20.73 MiB + sqrequest 1.56 MiB = 22.30 MiB | 261.63 MiB | 11.7x smaller |
| Download package | 7.59 MiB (.tgz) | not measured locally | — |
| Install dir | 22.30 MiB (two files) | 261.6 MiB (~/.opencode) | 11.7x smaller |
| Home disk after cold `models` | 2.88 MiB | 1.32 MiB | **official smaller** |
| `--version` / `--help` median | 21.5 / 21.8 ms | 127.9 / 123.9 ms | ~6x faster |
| `--help` peak RSS | 24.5 MiB | 84.1 MiB | 3.4x less |
| `models` cold / hot | 813 ms, 75.8 MiB / 94 ms | 4923 ms, 84.0 MiB / 160 ms | 6.1x / 1.7x faster |
| TUI first output | 18–47 ms | 136–314 ms | faster |
| TUI idle / peak RSS | 110–126 / 133–147 MiB | 173–575 / 211–644 MiB | less |
| Long-session peak RSS | 134 MiB worst case (docs/LOWMEM-512M.md) | not measured same-method | — |
| Streaming frame cost | 2.52 ms avg, 60 fps cadence | not measured same-method | — |

Notes: no Bun/Node/curl needed (sqrequest is a separate OCaml
program next to the executable; download both release assets into
the same directory). Recommended minimum RAM 512 MiB; worst
measured peak 134 MiB. Official TUI RSS varied widely between
runs, so ranges are shown.

## Status (2026-12-17, batches 1–10 + audit/gap 1–22/wiring batches + user-test fixes integrated; releases v2.5.1-0.1.0 to 0.1.5)

- 239 library modules (~251k lines), 284 test files (~89k test
  lines); conformance vs the original binary 461/461 cases
  verified byte-identical, and all 46 help entries diffed
  identical. Observable behavior ~96%, deep semantic coverage
  ~89% (evidence, full-runtest failures and remaining gaps in
  docs/GAP-AUDIT.md). CLI
  argument parsing (missing-value suffixes, Did-you-mean,
  unexpected positionals, combined short flags, integer-flag
  schema ranges, non-TTY immediate errors) aligned.
- CLI: every command executes for real (no stubs) — root TUI, `run`,
  `mini`, `acp`, `api` (incl. streaming), `auth` login/logout/export/
  import/switch, `login`, `mcp` (+ auth/logout), `plugin`
  add/check/update/remove, `models`, `stats`, `session`, `machine`
  add/list/remove/update, `pair` (QR), `reload`, `service`, `serve`,
  `upgrade`/`uninstall`, shell completions (bash/zsh/fish/powershell,
  byte-identical scripts).
- Core: paths/config discovery, JSONC load/merge, full
  Session.Info model (projectID/location/subpath/fork/cost/tokens),
  SQLite persistence with all 78 migrations ported and the full
  33-table schema bootstrap (old DBs upgrade in place, legacy
  auth.json imported), permission engine, shell-command analysis
  (bash + PowerShell), agents, instructions/skills, compaction,
  formatter subsystem (26 builtins, edit/write/patch formatting),
  goal state machine, worktree/workspace subsystem, identity
  (OIDC + command) sign-in, v1 session migration projection,
  catalog dateCosts/CompiledSnapshot.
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
  skill/wait/cancel/request_secret (wait/cancel cover shell/
  image/video background jobs) and 29 namespace tools
  (opencode.*/machine/automation/artifact/mcp) with cli host
  wiring, image resize normalization, codemode `execute` (JS host
  with context-realm sandbox confinement, BM25 field-weighted
  search, tool-schema JSON→TS signatures, repl persistence, async
  jobs, agents handler, suspend/resume journal replay with
  LostNative bindings, snapshot hooks, session trim blobs,
  durable shell/agent phases, hooks-once) plus
  execute/structured_output and the remaining built-ins in the
  model tool table with model-policy filtering; compaction
  admission/wake/boundary drain, auto/overflow triggers,
  prompt-cache prefix reuse, usage/cost; media lowering into all
  adapters with unsupportedParts, cache-policy and media-limit
  wired; multi-step runner shared by run/TUI/ACP.
- Server: 217 protocol routes with handlers (incl. pair/connect,
  machine link WebSocket + Noise XX handshake + protocol-4 mux-v1
  channels/credits/bulk + driver processes, iroh carrier/relay
  policy, link hibernate persist/resume, session deep handlers
  fork/move/compact/revert/form/inbox with SQLite persistence,
  pty daemon (protocol v9, handoff ticket, pipe processes) +
  shell registries with websocket connect,
  generate/voice/space routes with real ops, location-scoped lists
  seeded with real data), SSE event stream, service lifecycle,
  mux channel classes, peer forward RPC, push P-256 ECDH+HKDF.
  Space rows and machine registry/invitations persist in SQLite;
  artifact/automation/blob/secret/push/credential groups persist
  in DB; blob write-side externalize with refcounts. MCP stdio +
  remote HTTP/OAuth incl. prompts/resources/async elicitation,
  list_changed listen, pooling, the 2026-07-28 protocol
  revision, Events/Skills/Apps extensions, x-mcp-header
  mirroring, transient retry, session-expired recover and
  prompt/markdown commands. Plugin hooks, JS plugin host
  (promise + Effect forms with completed Schema/Schedule-cron/
  Stream/Layer/Context shim, reverse RPC with schema validation,
  generation activation/restart/reuse, transform editors + State
  group/batch/notify, exports-map + installed-package
  resolution). ACP stdio JSON-RPC.
- TUI: notty backend with cell-exact dialog/panel/select/connect
  sub-view/toast/image rendering, legacy variants, mouse layer,
  connect executor wired in cli, backdrop dimming, transcript
  scrollbar, shell layout, message/markdown/diff, 39 slash
  commands incl. singular aliases (`/model` `/agent` `/session`
  `/theme` `/q` `/quit` `/connect`), all dialogs (help/settings/
  status/debug/usage/mcp/variant/skill/rename plus open/workspaces/
  highlights/pair/update/experiments/stash/image-preview/
  shell-output/error-details) with side effects and data feeding
  wired, toast queue, fuzzysort scoring, grapheme/terminal width,
  localeCompare, sidebar/tabs/composer, input editing, 35 builtin
  themes, live turn. Mini: live turn, streaming scrollback, queue,
  blockers.
- Original unit tests ported in part (session/permission/ai-core/
  tool/tui/provider/server/config groups, plus ai cache-policy/
  media-input/image-sizing/auth/error-partial/request-encoding/
  raw-events/compaction/generation/adapter and core mime/
  oauth-page/flag/model/media-limit/repository/error-summary/
  which/handoff/fetch/inventory/provider-options/shell-result/
  private-executable/fs-util, embedding/compile-merge, pdf/
  wellknown/shared-cache/usage-limits/reference, loop-steps/
  tool-updates/api, config-observers/tool-output/snapshot/
  event-logger/bus/location).
- Release packaging aligned with the original installer shape
  (channel/version/target/pack/install; see `docs/RELEASE.md`).
  Bench vs original: `docs/BENCH.md`.

Known gaps are summarized in `docs/GAP-AUDIT.md`, split into
basic functionality still missing (priority) vs optimization/
fidelity. The replica is not yet complete. Success criterion met
2026-12-17: official free model muse-ember-1.1-free runs real
inference through the replica (Bun fetch transport fingerprint;
see report.md). Internal version 0.1.x is shown in --help
(opencode-fast 0.1.6) and release tags; --version stays 2.5.1.
No bundled dependencies; first run lists system dependencies and
prompts to install missing ones. 0.1 scope excludes
cross-compilation and the no-bun fingerprint host (0.2).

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
- [x] Audit batch 2: full-surface gap audit + stub zero (credential
  chains AWS/Google ADC, heap-dump, acp login, session import URL),
  TUI per-screen dialogs + toast, formatter, MCP prompts/resources/
  elicitation, PowerShell analysis, session deep handlers, v1
  migration + dateCosts, docs refresh + bench round 4
- [x] Gap batch 3: cli wiring summary (formatter/identity/goal/seed/
  plugin/worktree/v1), TUI data feeding, plugin exports-map +
  registry, cohere embed + generate/voice/space routes,
  fuzzysort/grapheme/localeCompare, session full model + deep
  persistence, machine link Noise, pty socket
- [x] Gap batch 4: ai/core unit-test ports, codemode BM25 +
  signatures + async jobs, Effect Layer/Context/Schedule/Stream/
  interrupt + RPC schema validation, generate/voice real ops,
  space/machine SQLite persistence, machine mux-v1 + driver,
  cleanup (invented REPL deleted, YAML/WHATWG URL/legacy config)
- [x] Gap batch 5: cache-policy + media-limit wiring, agents-cli
  real child sessions, server attach_db + registry seed,
  conformance 73→171, ai/core unit-test ports
- [x] Gap batch 6: CLI parse alignment (conformance 374), media
  lowering + unsupportedParts, execute/structured_output tool
  table, compaction execution, TUI cell-exact dialogs/toast/
  image, release shapes, ai/core unit-test ports
- [x] Gap batch 7: remaining built-ins in model tool table,
  compaction boundary/auto/overflow wiring, TUI panels cell-exact,
  machine iroh/hibernate/pty-daemon, codemode sandbox/suspend,
  provider media/raw/encoding/ai.compact, ai/core unit-test ports
- [x] Gap batch 8: host hooks + skill/wait/cancel/env-secret,
  namespace tools, TUI select/usage/rename/mouse, cli wiring
  (codemode handoff/machine relays/pty handoff/release identity),
  server 217-route handler census, ai/core unit-test ports,
  docs census, conformance handler-error cases (380)
- [x] Gap batch 9: namespace/server cli wiring + DB persistence,
  TUI connect sub-views + legacy variants, compaction native/
  precompute/idle/Delta/jobs, MCP 2026-07-28 + pooling, media
  attachment paths + native routes + hosted tools + Gemini
  continuation + Bedrock Mantle, ai/core unit-test ports
- [x] Gap batch 10: connect executor cli wiring, compaction cli
  wiring + encrypted native replay, codemode LostNative/
  snapshot hooks/trim/durable phases/hooks-once, machine mux
  classes + peer forward RPC + push P-256, Effect shim
  completion, ai/core unit-test ports, docs census (381)
- [x] Gap batch 11: CLI integer-schema/non-TTY/agent-order fixes
  (conformance 400), blob externalize + env-secret entry +
  wait/cancel job coverage, TUI backdrop/scrollbar/legacy
  footers + location/skill/shell messages, MCP Events/Skills/
  Apps + x-mcp-header + retry/recover, release cross matrix/
  signing/channel renders/install progress, goal/identity/
  worktree/plugin depth + AISDKNative, ai/core unit-test ports
- [x] Gap batch 12: ai/core unit-test ports, cli wiring
  (worktree/AISDKNative/plugin/mcp-apps), codemode durable
  agent/shell + generate registry, server oauth/automation/push/
  stats, TUI legacy footers/scrollbar, provider classify/ChatGPT
  zstd/Vertex Mistral (conformance 408)
- [x] Gap batch 13: cli probed diffs, ai/core unit-test ports,
  TUI panel wiring, server WS tunnel/shell events/automation
  scheduling, MCP elicitation/pool, compaction media window,
  tools session-search/hosted websearch/ACP elicitation
- [x] User-test fixes + free success: TUI Enter/model dialog/
  dependency check, slash audit, serve wake, Bun fetch transport
  (muse-ember-1.1-free real inference), report.md fingerprint
- [x] Gap batch 14: tool continuation + permission ask wiring,
  system prompt/tool wire byte-identical, fingerprint
  discrimination, TUI panels, server web fallback/wake, MCP/ACP
  wiring, codemode fetch/Bun.file (conformance 421)
- [x] Gap batch 15: provider wiring, x25519/asset index, ACP
  permission, thinking hide/collapsed, server automation lease,
  machine iroh/graphics, TUI diff/plugins/stats/terminal,
  audit3 (conformance 455), dependency install prompt
- [x] Gap batch 16: keybind registry, serve API audit, codemode
  catalog/Bun.file/IDNA, async/job/transport ports, provider
  effort/namespace, TUI plugin/diff/terminal/thinking, server
  automation scheduler, cli stacks/env/config (conformance +13)
- [x] Gap batch 17: TUI color/geometry/mini/thinking-mode/tab
  crash/spinner/memory, bun locations, keybind dispatch, plugin
  check/update, diff base, async runner wiring, error shapes,
  deep config, openapi snapshot, asset events, per-directory
  config; releases v2.5.1-0.1.0/0.1.1, InstaBox main testing
- [x] Gap batch 18: frame perf root cause + FPS debug, session
  layout/tab strip/running footer, diff/dialog keybinds, free
  models order/detail, variant persistence, catalog instructions
  persistence, codemode catalog delta/locks/fetch headers,
  server web shell/asset watermark/per-directory gate/stats SQL,
  cli deep validation, ai/core unit-test ports; release 0.1.2
- [x] Gap batch 19: panel refresh, ACP previews, artifact
  manifest, attribution/config-watch, api/reload error shapes,
  async/native declarations, instruction epoch, free-limit
  upsell, tab overflow, sidebar/footer usage, knight-rider
  spinner, strict UTF-8, SSE 60fps, server pure layers,
  ai/core unit-test ports, audit6 (conformance 461); release
  0.1.3
- [x] Gap batch 20: JS TUI plugin host loading, knight 40ms,
  tab drag, metadata auto, sidebar refresh, long-session frame
  cliff fix, config watcher in TUI + domain reload, 401/pair
  error shapes, asset follow event-driven, automation guard,
  stats main SQL, codemode per-job diff/global mutation lock/
  fetch wake, plugin/MCP declaration read-in, fork epoch,
  ai/core unit-test ports, audit7 conformance 461/461,
  full-screen sidebar/tabs/footer 1:1 fixes
- [x] Gap batch 21: freeform wiring, fork epoch at-boundary,
  collect-incomplete, plugin slash/palette autoload, asset
  follow queue, stats SQL, config entry validation, codemode
  diff progress, ACP completed diffs, resize follow; release
  0.1.5
- [x] Gap batch 22: full-runtest debt cleared (3 fix groups),
  async startup, 429 List.nth crash fix, shift+letter
  keybinds, plugin dialog round-trip, chat freeform, payload
  schema wording, env gates, serve SSE tool progress

## System requirements

Linux x64 with glibc >= 2.35 (Ubuntu 22.04+). The binary is built on Ubuntu 24.04 but pins the two post-2.35 glibc symbols (fmod, __isoc23_strtol, both from the OCaml runtime) back to old versions in lib/pty_stubs.c, and release/build.sh fails if any GLIBC symbol above 2.35 slips in. Other system dependencies are checked on first run and the app prompts to install them.
