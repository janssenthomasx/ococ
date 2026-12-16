# Gap audit (2026-12-17, updated through gap batch 4)

Full-surface sweep of `lib/*.ml` (135 modules, 140 tests) for
`stub|TODO|FIXME|not implemented|not wired|later section|approximat|subset`
(excluding the bundled catalog snapshot and generated completions),
checked against the original source read as plain text. Conformance
vs the original v2.5.1 binary: 73/73; all 46 help entries identical.

## Cleared

- Audit batch 2 (`audit2-stub`): `lib/cli.ml` `stub_command` dead
  code deleted — no command prints "is not available in this build".
  `acp --login` runs the auth login flow; `session import <url>`
  fetches http(s); `debug heap-dump` client + server handler
  (remaining difference: OCaml Gc statistics, not a V8 heap
  snapshot). Runner credential chain: AWS `fromNodeProviderChain`
  (env, SSO cache, web identity, shared INI incl. credential_process
  and assume-role, ECS, IMDSv2) and Google ADC (authorized_user,
  service_account RS256 JWT, impersonated, external_account STS).
- Audit batch 2 lines: TUI per-screen dialogs (open/workspaces/
  highlights/pair/update/experiments/stash/image-preview/
  shell-output/error-details) + toast queue; formatter subsystem
  (26 builtins, edit/write/patch formatting); MCP prompts/
  resources/elicitation + prompt/markdown commands; PowerShell
  scanner/parse/permissions; session deep handlers (fork/move/
  compact/revert/form/inbox); v1 migration projection + catalog
  dateCosts/CompiledSnapshot.
- Gap batch 3: cli wiring summary (formatter/identity/goal/seed/
  plugin/worktree/v1 fed from cli); TUI data feeding (open/pair/
  update/experiments/stash/shell/usage + hooks); plugin exports-map
  resolution, transform registry, State group/batch/notify; cohere
  native embed + generate/voice/space routes; fuzzysort scoring,
  grapheme/terminal width, localeCompare; full Session.Info model,
  33-table schema bootstrap, session-deep persistence; machine link
  WebSocket + Noise XX handshake + join + remote file RPC; pty/
  persistent-pty/shell registries with websocket connect.
- Gap batch 4: ai unit-test ports (cache-policy, media-input,
  image-sizing, auth, error-partial) and core ports (mime,
  oauth-page, flag, model, media-limit); codemode BM25
  field-weighted search, tool-schema JSON→TS signatures, agents
  handler, async jobs; Effect Layer/Context/Schedule/Stream/
  interrupt + RPC schema validation; generate/voice real ops
  (runner/catalog/credentials, Realtime negotiation); space rows
  and machine registry/invitations persisted in SQLite; machine
  protocol-4 mux-v1 channels/credits/bulk + driver processes;
  cleanup — invented `lib/repl.ml` deleted, stale comments fixed,
  YAML anchors/tags/scalars, WHATWG URL, legacy config diagnostics.

## Remaining known gaps

- Official free models: wiring, companion requests and system
  prompts audited aligned; real inference is the success criterion
  and is tested only after completion (designated free model first,
  never big-pickle for testing, compared against the original
  binary under identical conditions).
- Codemode: vm subprocess host with context-realm guest globals;
  program suspend/resume via journal replay (plain blocks,
  idempotent reruns with the same key, durable start/wait/cancel,
  limits/active time across resumes, snapshot refusals). Replay
  re-executes the program, so non-deterministic programs can
  diverge; LostNative, session unload/trim blob store and snapshot
  hooks are not implemented; cli has not wired program suspend or
  durable shell phases into the execute tool yet.
- Cache-policy / media-limit: pure layers ported but not wired into
  anthropic/bedrock/chat body lowering or the runner request path
  (granular/ttl/manual cache, bound_media/record not fed).
- Goal/identity/worktree/plugin approximations: goal compact is a
  synthetic approximation and `/goal` has no server handler;
  identity discovery and token-endpoint auth negotiation are
  approximations; plugins load on every load_context (no generation
  reuse), transform merge is snapshot-level, installed-package
  exports resolution (node_modules lookup, main, `#` imports) not
  done; AISDKNative.rewrite not done.
- Effect shim subset: Schema codecs partial, interrupt is a Promise
  race (synchronous blocking code cannot be interrupted), Stream
  has no backpressure/concurrent merge, Schedule has no cron.
- TUI: dialogs render as line models (pair split layout, update
  buttons, real image pixels, hover/mouse unfinished); open data
  comes from the local store, not server sync; usage Console limits
  not fetched live; connect sub-views not rendered per screen.
- Server/machine/pty: mux pty/mcp/forward channel classes not done;
  iroh carrier/relay policy and link persist/hibernate/resume done
  (no native @number0/iroh QUIC binding, so listen answers "no Iroh
  build for this platform" and links stay on WebSockets);
  persistent pty runs in the external daemon (protocol v9,
  ownership, handoff ticket, pipe processes; VT model is physical
  lines); space/machine `attach_db` still needs
  the cli serve call; generate speech is non-streaming, video
  provider-specific fields/blob storage unfinished; single-threaded
  server/runner.
- MCP: elicitation form ask not wired to the real Form service/TUI;
  list_changed relists synchronously on next read; markdown/config
  command execution not wired into sessions.
- Protocol details: Responses hosted tools, Gemini continuation,
  Bedrock Mantle, media lowering unfinished; proxy CONNECT handling
  in mcp_remote/catalog_fetch/web paths not fully fixed; HTML entity
  table subset; image resize bytes not Photon-identical; YAML edges
  (complex mapping keys, set/omap tags, full timestamp timezone
  normalization); WHATWG URL IDNA/IPv4 host normalization.
- Original unit tests: 624 ai+core test files, only a subset ported
  (Effect/HTTP harness and cassette-style tests remain).
- Release: current-machine target only, no cross-compile/signing;
  not published to the original npm/opencode.ai update channels.
