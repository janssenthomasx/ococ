# Gap audit (2026-12-17, updated through gap batch 9)

Full-surface census of `lib/*.ml` (179 modules, ~187k lines, 174
tests) for stub/TODO/FIXME/not-implemented/not-wired/approximation/
subset markers (excluding the bundled catalog snapshot and generated
completions), cross-checked against the original source read as
plain text and the section reports of gap batches 5–9. Marker
search finds no TODO/FIXME and no command stub: the only
"not implemented" notes are codemode LostNative/session-unload/
snapshot-hooks and message variants not yet in `Message.t` (two
further notes — MCP 2026-07-28/pooling in `mcp_wiring.ml` and
codemode cli suspend wiring in `codemode_exec.ml` — are stale
comments; both landed in gap batches 8–9). Conformance vs the
original v2.5.1 binary: 381 cases byte-identical (stdout+stderr+
exit code; full run under load 380 pass + 1 timeout flake
(auth-login-unknown-provider) re-verified identical alone; see the header of `conformance/run.sh` for the probed diffs
deliberately not covered), all 46 help entries identical.

## Cleared since the gap-4 audit

- Gap batch 5: cache-policy wired into anthropic/bedrock/chat/
  alibaba lowering; media-limit bound into history with
  recoverMedia retry; agents-cli real child sessions/worker/llm/
  job notices; server attach_db for space/machine/session-deep +
  registry seed; conformance 73→171; ai/core unit-test ports
  (response/schema/extraction, command/logging/npm-config/kv).
- Gap batch 6: CLI argument parsing aligned (missing-value
  suffixes, Did-you-mean, unexpected positionals, `help <cmd>`,
  combined short flags, `--help=true`), conformance 171→374;
  media part lowering into five adapters + unsupportedParts in
  both runner prepares; execute + structured_output in the model
  tool table; compaction admission/wake/inbox/summary execution
  with checkpoint window history; TUI cell-exact notty dialog
  columns/buttons/toast overlay/image; release channel/version/
  target/pack/install shapes; ai/core unit-test ports
  (request-encoding/raw-events/compaction, repository/
  error-summary/which/image-limits).
- Gap batch 7: remaining built-ins (question/subagent/todowrite/
  webfetch/websearch) in the model tool table with model-policy
  filtering; compaction boundary drain + auto/overflow triggers +
  prompt-cache prefix reuse + usage/cost + session-model limit;
  TUI help/status/debug/usage/highlights/shell/error panels
  cell-exact incl. code-span coloring; machine iroh carrier +
  relay policy, link hibernate persist/resume, pty daemon
  (protocol v9, handoff ticket, pipe processes); codemode
  psychoscript sandbox confinement (context-realm guest) +
  suspend/resume journal replay; provider media parts for
  alibaba/cohere/mistral, assistant media replay, raw events on
  all protocols, request-encoding config feeding, ai.compact
  endpoint/trigger execution; ai/core unit-test ports
  (generation polling/adapter routes, handoff/fetch/inventory/
  provider-options/shell-result/private-executable/fs-util).
- Gap batch 8: host hooks wired in cli (question form,
  subagent child sessions, websearch provider selection/failover)
  plus skill/wait/cancel/env-secret leaves with redactor;
  29 namespace tools (opencode.*/machine/automation/artifact/mcp)
  in the registry with schemas and codemode catalog paths; TUI
  select dialog + usage structured rows + rename prompt
  cell-exact with a mouse event layer; cli wiring for codemode
  handoff suspend, machine_relays config, pty handoff feeding,
  model parameter, release channel/version identity, handler
  error pretty-printing; server census — all 217 protocol routes
  have handlers (64 previously fell through to No handler), event
  and error tables completed; ai/core unit-test ports (embedding/
  compile merge, pdf incl. R6 hardened hash, wellknown,
  shared-cache, usage-limits, reference); conformance 374→380.
- Gap batch 9: namespace host handlers wired in cli (session/
  worktree/models/artifact/automation/machine/mcp, gates from
  flags/config, dynamic artifact_create description); server
  hooks wired in cli (command registry, generate, websearch,
  rpc) and artifact/automation/blob/secret/push/credential DB
  persistence with integration connect landing credentials; TUI
  connect sub-views cell-exact (oauth/command/key/code/paste/
  accounts/form) plus legacy (new-designs off) variants and
  structured usage feeding; compaction native path, background
  precompute with idle resume, Delta events, compaction_jobs
  lists (executor level); MCP 2026-07-28 protocol revision,
  async elicitation, list_changed listen, connection pooling;
  media AttachmentPaths feeding, native mistral/cohere/alibaba
  routes, Responses hosted tools, Gemini continuation, Bedrock
  Mantle; ai/core unit-test ports (loop-steps/tool-updates/api,
  config observers/tool-output/snapshot/event-logger/bus/
  location/file-diff).

## Remaining known gaps

- Official free models: wiring, companion requests and system
  prompts audited aligned; real inference is the success criterion
  and is tested only after completion (designated free model
  first, never big-pickle for testing, compared against the
  original binary under identical conditions).
- CLI handler errors: probed diffs recorded in the
  `conformance/run.sh` header — original stack traces missing
  (service get/set/unset unknown key verified; mcp logout,
  plugin check/update, session import missing file recorded
  earlier); `session list --max-count 0/-1` accepted here (then
  lists), schema-rejected in the original; non-integer/overflow
  integer-flag values (`--max-count 1.5`, stats `--limit` and
  serve `--port` huge) wording differs ("Expected an integer" vs
  "Expected a string representing a finite number"); `mini`
  without a TTY stdout and `auth switch <unknown>` without a TTY
  error immediately in the original but hang here; `run --agent
  <unknown>` validation order vs model resolution recorded
  earlier. State/network surfaces (api, upgrade, machine remove,
  stats content, models --search) not conformance-covered.
- Tools: registry now holds the direct built-ins, skill/wait/
  cancel/request_secret and the 29 namespace tools, all with cli
  host wiring. Remaining: machine forward peer-link RPC not
  implemented (honest failure after known/online checks); MCP
  events capability absent (empty list when connected); artifact
  plugin providers not wired (local only); session search is an
  in-memory scan approximating FTS ranking; publish/external-
  directory permission asks not asserted inside namespace
  handlers; wait/cancel cover codemode jobs + subagent sessions
  only (shell background jobs, image/video jobs, stop-tree
  cascade not done; running child stream cannot truly interrupt);
  env-secret has no set/remove entry point yet (/secret command
  and server route pending in the tool path; server secret group
  exists); websearch hosted opencode provider not implemented,
  OAuth/external credentials not resolved; skill MCP-origin
  (virtual files) not wired; form UI is a terminal prompt, not
  the TUI dialog/ACP elicitation.
- Compaction: native provider compaction, background precompute
  with idle resume, compaction_jobs lists and Delta streaming
  events are implemented in the executor and wired from cli
  (native_of/cache ttl from merged model settings, jobs/idle
  flags, summarize_stream deltas, native_compact through the
  session model's Responses route with retained user messages,
  codemode running jobs as outstanding background, precompute
  before the step and at idle, resume before promote); encrypted
  native items decode from native.messages and replay in
  Responses lowering (summary-text checkpoints in Anthropic),
  other protocols reject them. Remaining: retained/native user
  media parts do not round-trip through window decode, shell/
  image/video background jobs are not fed to running_background,
  idle cache ttl comes from model settings rather than the
  finish usage, retry policy inside deliver not done; fitOutput
  cap not fed to transport; estimate is a recent-text
  approximation; prompt/move controls still drain on their own
  paths.
- Codemode: vm subprocess host with context-realm guest globals;
  program suspend/resume via journal replay (plain blocks,
  idempotent reruns with the same key, durable start/wait/cancel,
  limits/active time across resumes, snapshot refusals), wired
  into the execute tool with handoff-signal snapshots. Replay
  re-executes the program, so non-deterministic programs can
  diverge; LostNative, session unload/trim blob store and
  snapshot hooks are not implemented; durable shell phases not
  registered (shell stays plain, blocks suspend); snapshot header
  state is empty, 7-day sweep not wired; fetch has no
  permission/redirect per-hop checks; Bun.file size is 0, Glob
  scanSync errors, URL parsing is a subset.
- Media: AttachmentPaths fed by the runner and PDF R6
  needsPassword done; alibaba/cohere/mistral native routes
  switched. Remaining: blob write-side externalize not done
  (stored-ref read/hydrate/path works); hosted-tool declaration
  via config tools not wired; Vertex Mistral package not routed;
  Mantle Messages effort-update limits not modeled; Gemini
  continuation raw-frame recovery details not done; session
  assistant messages have no media variant (matches the original
  session schema; replay is an ai-layer capability); Bedrock
  SigV4 route does not compress; ChatGPT zstd default not wired.
- Goal/identity/worktree/plugin approximations: goal compact is a
  synthetic approximation and `/goal` has no server handler;
  identity discovery and token-endpoint auth negotiation are
  approximations; plugins load on every load_context (no
  generation reuse), transform merge is snapshot-level,
  installed-package exports resolution (node_modules lookup, main,
  `#` imports) not done; AISDKNative.rewrite not done; worktree
  plugin strategies arrive pre-loaded (JS host does not expose
  worktree.transform callbacks), stored rows in-memory not the
  sqlite worktree table, dialog fuzzy filtering is substring.
- Effect shim subset: Schema codecs partial, interrupt is a
  Promise race (synchronous blocking code cannot be
  interrupted), Stream has no backpressure/concurrent merge,
  Schedule has no cron.
- TUI: dialogs/panels/select/connect sub-views/toast/image are
  cell-exact notty with legacy variants and a mouse layer;
  remaining differences are the rgba backdrop dimming (notty
  cells have no alpha), kitty/sixel image protocols (halfblock
  only), media:/http(s) image sources needing client bytes,
  pair/highlights/shell scrollbars and sticky scroll, OSC8 link
  marks, no-keypress hover motion (notty has Press/Drag/Release
  only), connect executor not wired in cli (actions emitted via
  hook; oauth/command/key execution and attempt polling feeding
  pending), connect mouse layer and prompt cursor following not
  done, form validation wording pending; open data comes from
  the local store, not server sync; usage Console limits not
  fetched live.
- Server/machine/pty: all 217 routes have handlers and the
  artifact/automation/blob/secret/push/credential groups persist
  in DB; remaining: push P-256 ECDH+HKDF secret derivation not
  implemented (random placeholder, kv shape aligned);
  integration oauth/command attempts do not run real auth flows;
  mcp add/connect/disconnect mutate the runtime set without truly
  connecting; plugin check does not truly check updates;
  automation run does not execute its action; session
  stats/contextUsage/contextRaw are history-aggregation
  approximations; session.shell emits no shell.started/ended
  events and stores no message; log is history-synthesized, not
  the durable event log, follow does not push live;
  browser.tunnel and mcp.client WebSocket upgrades not wired into
  the serve loop; mux pty/mcp/forward channel classes not done;
  iroh carrier/relay policy and link persist/hibernate/resume
  done (no native @number0/iroh QUIC binding, so listen answers
  "no Iroh build for this platform" and links stay on
  WebSockets); persistent pty runs in the external daemon
  (protocol v9, ownership, handoff ticket, pipe processes; VT
  model is physical lines; shell registry not moved to pipe);
  generate speech is non-streaming, video provider-specific
  fields/blob storage unfinished; single-threaded server/runner.
- MCP: 2026-07-28 revision, async elicitation, list_changed
  listen and pooling done. Remaining: modern envelope/input
  shapes inferred from in-repo test fixtures (SDK not in repo);
  x-mcp-header mirroring and HeaderMismatch relist retry not
  done; MCP Events/Skills/Apps extensions not implemented;
  pool elicitation race approximated by first holder, no
  credential watcher, endpointLoads serialization/maintenance
  prune/saved-tools resilience not wired; remote transient retry
  and session-expired auto-recover not done; elicitation form ask
  not wired to the real Form service/TUI.
- Protocol details: proxy CONNECT handling in
  mcp_remote/catalog_fetch/web paths not fully fixed; HTML entity
  table subset; image resize bytes not Photon-identical; YAML
  edges (complex mapping keys, set/omap tags, full timestamp
  timezone normalization); WHATWG URL IDNA/IPv4 host
  normalization; message variants location-switched/skill/shell
  decode to an error (not yet in Message.t); heap-dump is OCaml
  Gc statistics, not a V8 heap snapshot.
- Original unit tests: 624 ai+core test files, only a subset
  ported (Effect/HTTP harness and cassette-style tests remain;
  generation/adapter ports use a virtual clock / injected send;
  new ai_loop/tool_updates/api_with, config-observer, wellknown,
  shared-cache, usage-limits and reference modules are not yet
  wired into cli/server paths).
- Release: channel/version/target/pack/install shapes aligned and
  release identity wired into cli (env-driven; original embeds at
  build time); current-machine target only, no
  cross-compile/signing/Homebrew/scoop; not published to the
  original npm/opencode.ai update channels; install download
  still needs OPENCODE_RELEASE_BASE_URL + latest.txt, no progress
  bar.
