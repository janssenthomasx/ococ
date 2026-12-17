# Gap audit (2026-12-17, updated through gap batch 17 + user-test fixes)

Full-surface census of `lib/*.ml` (229 modules, ~237k lines, 243
test files) for stub/TODO/FIXME/not-implemented/not-wired/approximation/
subset markers (excluding the bundled catalog snapshot and generated
completions), cross-checked against the original source read as
plain text and the section reports of gap batches 5–13 plus the
user-test fix lines. Marker search finds no TODO/FIXME (the one hit
is placeholder prompt text) and no command stub.
Conformance vs the original v2.5.1 binary: 455 cases verified
byte-identical at batch 15 (stdout+stderr+exit code), +13 cases
added in batch 16 cli line (~468 defined: 376 direct run_case
plus loop-generated; full rerun pending), all 46 help entries
identical. Releases: v2.5.1-0.1.0 and v2.5.1-0.1.1 published
(opencode-fast-linux-x64); binary also copied to InstaBox main
for testing (free quota on that egress IP exhausted for
muse-ember-1.1-free, subq-savant-1.4-free answered hello).
Success criterion met 2026-12-17: the replica runs the official
free model muse-ember-1.1-free for real inference (answer 42);
the gateway judges free quota by Bun fetch transport fingerprint,
so provider requests go through a Bun fetch host when bun is
present (see report.md).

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

- Gap batch 12: ai/core unit-test ports (effort-updates,
  session-usage/builtins/file-access/model-policy); cli wiring
  (worktree sqlite store, AISDKNative rewrite call sites, plugin
  installed ~name, mcp apps flag, config observers/tool-output/
  snapshot, live overlay read side); codemode durable agent/shell
  + plugin hooks wired into execute, generate_image/generate_video
  in the model registry with host handler; server real oauth/
  command flow, automation execution, durable event log, push
  sender/watcher, session stats aggregation; TUI remaining legacy
  footers, session.toggle.scrollbar, transcript scroll state;
  provider classify context feeding, decision/embedding routing,
  ChatGPT zstd default, Vertex Mistral route.
- Gap batch 13: cli probed diffs fixed (normalized integer schema
  echo, auth login/export non-TTY, session delete schema, machine
  machines-disabled); ai/core unit-test ports (executor/loop/
  websocket-pool, entry-observer/session-search/pty-ticket/
  keyed-mutex); TUI panel wiring (go-upsell/btw/goal/execute/
  alert/export/workspace, ctrl+alt scroll keys, OSC8 link click,
  sticky submit); server WebSocket browser tunnel + client MCP
  attach, session.shell events, log live tail, automation
  scheduling, push plugin hook; MCP elicitation form state,
  credential watcher, pool race, endpoint loads, saved-tools
  prune; compaction retained media window, background jobs
  feeding, deliver retry, fitOutput cap, shaped estimate; tools
  session-search FTS, hosted websearch credentials, MCP skills,
  artifact providers, ACP form elicitation.
- User-test fixes (2026-12-17): TUI Enter submits (ICRNL cleared),
  model dialog performance (available catalog + linear grouping),
  background catalog refresh, startup dependency check (first-run
  full list, required-missing prompt+exit, no bundling); prompt
  padding/centered home prompt/forced redraw; slash audit (exact
  match priority, typed-slash dispatch, visible command feedback,
  /model + /models switch); serve ECHILD crash, model/provider/
  agent lists, prompt execution wake; free-model Bun fetch
  transport + trace headers + OPENCODE_CONFIG_CONTENT + legacy
  provider options migration (report.md).

- Gap batch 14: tool-call continuation + permission ask wiring
  (multi-step stream_turn, TUI/run/mini/serve ask surfaces,
  blocking permission registry; user tool-hang fixed); system
  prompt + tool wire byte-identical (10984 bytes); Bun
  fingerprint discrimination experiments (report.md appendix);
  TUI metadata names/centering/timeline/fork/panels; server web
  fallback + command/synthetic wake + turn-failure shape; MCP
  cli wiring + ACP elicitation; codemode fetch permission,
  Bun.file, Glob scanSync, URL subset; conformance 421.
- Gap batch 15: provider projection/hosted/effort wiring,
  Bedrock signed compression, Gemini raw frame; x25519 +
  session-asset index wired; ACP permission, codemode ask
  inheritance, intermediate-step persistence; thinking hide by
  default + collapsed Thought group + toggle; server automation
  lease/slots, defect response; machine iroh endpoint semantics,
  kitty/sixel graphics; TUI timeline/fork execution, diff tree,
  plugins/stats/terminal panels, kitty CSI-u; audit3 313 probes,
  conformance 455. Dependency install prompt (y/n, English,
  missing list first) per user order; no bundled dependencies.
- Gap batch 16: keybind registry (242 definitions) + serve API
  audit (openapi document, project list shape); codemode catalog
  instructions entry, Bun.file permission wiring, URL IDNA;
  async-tools/job-outcomes/request-transport ports; provider
  effort markers/namespace projection; TUI plugin inventory,
  diff sources, terminal SGR, thinking click; server automation
  scheduler loop, asset query, sqlite mutex; cli handler stacks,
  env gates, nested config validation; conformance +13 cases.
- Gap batch 17 + user-test fixes: TUI color SGR accumulation
  (fg+bg survive), agent metadata/border color, syntax
  highlight; horizontal tabs default, home/session geometry,
  prompt footer location+branch, free-models dialog, mini
  colors; thinking mode (variants fed, ctrl+t cycle, variant
  syncs metadata+request); tab/control-char sanitize (notty
  crash), spinner ticker thread + render throttle, GC compact
  after catalog (RSS 169MB -> 58-63MB, below original 85MB);
  bun well-known locations + free curl-fallback warning;
  keybind dispatch + config override, plugin check/update real
  outdated, diff base picker, agent color override; async/job/
  transport runner wiring; plugin-add/api error shapes, deep
  config validation; server full openapi schema snapshot
  (171 paths/626 schemas), asset catch-up diff events,
  per-directory automations config; provider persistent/
  context-management gating, catalog instructions state.

## Remaining: A. Basic functionality still missing (priority)

User directive 2026-12-17: finish basic functionality first,
optimization after. In priority order:

1. TUI panel data refresh after turn/shell/panel-open (wire line
   aborted on merge conflict; panels still show startup snapshot
   until reopened in some paths).
2. Variant preference persistence per model (model-preference
   file); empty-variants dialog instead of toast approximation.
3. Catalog instructions state persistence feeding from
   cli/session (provider + codemode catalog delta storage).
4. Async tools declaration channel from core registry (today
   settings.asyncTools + gpt-6 id heuristic); fold final-position
   exactness; media outcomes wired into Google speech/
   transcription parse path; hosted-tool config declaration.
5. Keybind registry for diff-panel and dialog select/input keys
   (global/leader/plugins done); JS TUI plugin activate/
   deactivate runtime; plugin check for git/pinned targets.
6. Diff base selector debounce/remote search + per-location
   memory; snapshot-exact turn diff; terminal theme palette,
   checkpoint/replay, entry title updates.
7. Server: /doc HTML, asset incremental follow queue +
   unchecked-file retry, per-directory config in handler-level
   gating + cache invalidation, original web frontend bundle
   (today minimal shell), automation watch-expiry/demote races.
8. ACP permission tool-input/diff previews (Permission.request
   lacks tool input); artifact snapshot/manifest/record tables.
9. Codemode: Bun.file diff-record/mutation lock, fetch
   opencode header/directory injection, sync size/stat exactness.
10. Config deep validation remaining fields (capabilities/
    variants/compatibility/settings, agent request, experimental
    policies); api endpoint-resolution error shape; remaining
    handler stack traces; attribution/config-watch/session
    update-remove wiring into plugin host/watcher/cli.
11. Free-models dialog order/detail rows/background dim/footer
    position; free-limit Go upsell dialog + assistant footer
    duration; autocomplete candidate set/order/right border;
    mini display names beyond mapped providers.
12. Original unit tests: only a subset of 624 ai+core files
    ported; continue ut-ai/ut-core batches (loop/media/promise/
    realtime/speech/transcription/video/exports etc.).
13. Deferred by user for 0.1 (basic but 0.2 scope): true iroh
    QUIC native binding; cross-compilation/signing/notarization/
    multi-platform release; B-prototype uSockets+BoringSSL
    no-bun fingerprint host.

## Remaining: B. Optimization / fidelity (after basics)

- TUI waterfall render throughput (user-measured single-digit
  token/s vs model 100 token/s; incremental render cache,
  frame budget) and spinner smoothness under load. Explicitly
  deprioritized by user 2026-12-17 behind basic functionality.
- Syntax highlighting tree-sitter fidelity (multiline comments/
  template strings), dim/strikethrough styles notty lacks.
- Protocol edges: proxy CONNECT in mcp_remote/catalog/web,
  HTML entity table, Photon-identical image resize, YAML edges,
  URL IDNA/IPv4 normalization, V8 heap-dump shape, stack-trace
  frame exactness beyond probed cases.
- Stats SQL aggregation vs memory, schema rejection wording,
  Effect Schema ParseError tree wording, Schedule cron timezone/
  TestClock, Hash.sha256.
- Machine graphics geometry (kitty file transport, sixel cell
  scaling), home background full-screen color, dialog dimming
  of uncolored segments, hover motion (notty limitation).

## Remaining known gaps (detail, pre-batch-14 wording kept for reference)

- Official free models: success criterion met (muse-ember-1.1-free
  real inference, 2026-12-17). Remaining: without bun on the
  machine the gateway rejects free requests (curl fallback);
  replicating the Bun TLS fingerprint without bun needs a
  hand-written ClientHello + TLS 1.3 stack with MLKEM risk
  (report.md); system prompt/tools description diffs recorded
  there remain.
- CLI handler errors: probed diffs recorded in the
  `conformance/run.sh` header — original stack traces missing
  (service get/set/unset unknown key verified; plugin
  check/update, session import missing file recorded earlier);
  State/network surfaces (api,
  upgrade, stats content) not conformance-covered.
- Tools: registry now holds the direct built-ins, skill/wait/
  cancel/request_secret and the 29 namespace tools, all with cli
  host wiring. Remaining: machine forward data plane needs the
  iroh worker (peer RPC done; no native QUIC binding, see
  server/machine); publish/external-directory permission asks not
  asserted inside namespace handlers; wait/cancel cover
  codemode/subagent/shell/image/video jobs (stop-tree cascade
  not done; running child stream cannot truly interrupt; shell
  cancel kills the pid, not the process group); env-secret TUI
  entry is project-scope only and emits no env_secret.updated
  from cli/TUI; form UI is a terminal prompt (ACP elicitation
  schema/answer done, connection round-trip not wired); artifact
  console provider registered but tool execution still local.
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
  other protocols reject them. Remaining: assistant media parts
  have no session variant (matches original schema); idle cache
  ttl from model settings rather than finish usage; retry hook
  not fed the plugin session.retry hook; prompt/move controls
  still drain on their own paths.
- Codemode: vm subprocess host with context-realm guest globals;
  program suspend/resume via journal replay (plain blocks,
  idempotent reruns with the same key, durable start/wait/cancel,
  limits/active time across resumes, snapshot refusals), wired
  into the execute tool with handoff-signal snapshots. Replay
  re-executes the program, so non-deterministic programs can
  diverge (journaled host functions lose their receiver on
  resume; LostNative covers saved repl bindings); snapshot
  header state is
  empty, 7-day sweep not wired; trim thresholds approximate the
  psychoscript original; fetch has no permission/redirect
  per-hop checks; Bun.file size is 0, Glob scanSync errors, URL
  parsing is a subset.
- Media: AttachmentPaths fed by the runner, PDF R6
  needsPassword and blob write-side externalize done;
  alibaba/cohere/mistral native routes switched. Remaining:
  hosted-tool declaration via config tools not wired;
  Mantle Messages effort-update limits not modeled; Gemini
  continuation raw-frame recovery details not done; session
  assistant messages have no media variant (matches the original
  session schema; replay is an ai-layer capability); Bedrock
  SigV4 route does not compress.
- Goal/identity/worktree/plugin: server goal command, identity
  issuer validation + token auth negotiation, worktree sqlite
  store + fuzzysort dialog, plugin installed-package resolution
  + generation reuse and the AISDKNative rewrite are done.
  Remaining: AISDKNative.native_options not fed; goal judge
  generate lacks
  session history; identity basic-first/undeclared-post are
  inferred, private_key_jwt unsupported; plugin resolution
  unions Node/Bun divergences, module/browser fields unhandled;
  worktree.transform callbacks not exposed by the JS host;
  transform merge is snapshot-level.
- Effect shim: Schema/Schedule (incl. cron)/Stream (merge,
  bounded backpressure)/Layer/Context completed. Remaining:
  interrupt is a Promise race + cancelers (synchronous blocking
  code cannot be interrupted); Schema error wording approximates
  the ParseError tree, AST-level API partial; Schedule cron
  timezone and TestClock not done; Config/Logger minimal;
  Hash.sha256 not implemented (no synchronous crypto).
- TUI: dialogs/panels/select/connect sub-views/toast/image are
  cell-exact notty with legacy variants, a mouse layer, connect
  executor wired in cli and backdrop dimming approximated by
  scaling truecolor cells (uncolored segments keep the terminal
  default); remaining differences are kitty/sixel image
  protocols (halfblock only), media:/http(s) image sources
  needing client bytes, no-keypress hover
  motion (notty has Press/Drag/Release only), kitty CSI-u keys
  not parsed by notty, metadata id-shaped not display names,
  home prompt bottom-anchored not vertically centered; open data
  comes from the local store, not server sync; usage Console
  limits not fetched live.
- Server/machine/pty: all 217 routes have handlers and the
  artifact/automation/blob/secret/push/credential groups persist
  in DB and push secrets derive via real P-256 ECDH+HKDF;
  remaining: mcp add/connect/disconnect mutate the runtime set
  without truly connecting; plugin check does not truly check
  updates; web UI HTML fallback missing (old v1 paths 404);
  session.command/synthetic not wake-wired; mux channel classes
  and peer forward RPC done
  (peer data plane still needs the iroh worker);
  iroh carrier/relay policy and link persist/hibernate/resume
  done (no native @number0/iroh QUIC binding, so listen answers
  "no Iroh build for this platform" and links stay on
  WebSockets); persistent pty runs in the external daemon
  (protocol v9, ownership, handoff ticket, pipe processes; VT
  model is physical lines; shell registry not moved to pipe);
  generate speech is non-streaming, video provider-specific
  fields/blob storage unfinished; single-threaded server/runner.
- MCP: 2026-07-28 revision, async elicitation, list_changed
  listen, pooling, Events/Skills/Apps extensions, x-mcp-header
  mirroring with HeaderMismatch relist retry, transient retry
  and session-expired recover done. Remaining: modern
  envelope/input shapes inferred from in-repo test fixtures
  (SDK not in repo) and the skills extension ID unverified;
  JSON-schema matcher is a subset ($ref uninspectable); events
  list_changed shares the tools/prompts/resources listen stream;
  cli does not yet pass form_state/kv_db/workspace_id into
  Mcp_wiring.create, so production elicitation/saved-tools are
  not fed; retry backoff not wired into lifecycle revive.
- Protocol details: proxy CONNECT handling in
  mcp_remote/catalog_fetch/web paths not fully fixed; HTML entity
  table subset; image resize bytes not Photon-identical; YAML
  edges (complex mapping keys, set/omap tags, full timestamp
  timezone normalization); WHATWG URL IDNA/IPv4 host
  normalization; heap-dump is OCaml
  Gc statistics, not a V8 heap snapshot.
- Original unit tests: 624 ai+core test files, only a subset
  ported (Effect/HTTP harness and cassette-style tests remain;
  generation/adapter/decision ports use a virtual clock /
  injected send; several new pure modules — ai_loop/
  tool_updates/api_with, config-observer, wellknown,
  shared-cache, usage-limits, reference, decision — are not yet
  wired into cli/server paths).
- Release: channel/version/target/pack/install shapes aligned,
  release identity wired into cli (env-driven; original embeds
  at build time), 12-target cross matrix + signing shapes +
  Homebrew/AUR/WinGet/Docker renders + install progress bar
  done (original has no scoop channel). Remaining: true
  cross-compilation (per-triple OCaml toolchains unverified),
  real signing/notarization credentials, publishing to the
  original npm/opencode.ai update channels; install download
  still needs OPENCODE_RELEASE_BASE_URL + latest.txt.
