# Gap audit (2026-12-17, updated through gap batch 20 + user-test fixes)

Full-surface census of `lib/*.ml` (239 modules, ~245k lines, 269
test files, ~86k test lines) for stub/TODO/FIXME/not-implemented/
not-wired/approximation/subset markers (excluding the bundled
catalog snapshot and generated completions), cross-checked against
the original source read as plain text and the section reports of
gap batches 5-20 plus the user-test fix lines. Marker search finds
no TODO/FIXME (hits are the todowrite tool/table and the HTTP 501
reason phrase) and no command stub.
Conformance vs the original v2.5.1 binary: 461/461 cases verified
byte-identical (stdout+stderr+exit code) in the batch-20 audit
line, all 46 help entries identical. Releases v2.5.1-0.1.0 through
v2.5.1-0.1.3 published (opencode-fast-linux-x64, no binaries in
chat); each completed binary is also copied to InstaBox main for
testing (free quota on that egress IP exhausted for
muse-ember-1.1-free - known IP limit, not a code defect;
subq-savant-1.4-free answered hello there).
Success criterion met 2026-12-17: the replica runs the official
free model muse-ember-1.1-free for real inference (answer 42);
the gateway judges free quota by Bun fetch transport fingerprint
plus the full companion request (system prompt byte-identical,
tool wire, headers, body shape - any one missing is 429), so
provider requests go through a Bun fetch host when bun is present
(see report.md). Bun is never embedded; 0.1 keeps the system-bun
transport, the no-bun fingerprint host is 0.2 scope.

Progress estimate (evidence-based, 2026-12-17): observable
behavior ~95% (conformance 461/461, 46/46 help, 217/217 protocol
routes with handlers, free-model inference, screenshot-driven TUI
fixes through full-screen sidebar/tabs/footer), deep semantic
coverage ~88% (only a subset of the original 624 ai+core
unit-test files is ported and the pure-layer/wiring gaps in
section A remain).
Full runtest evidence (census4, 2026-12-17, this worktree):
dune build bin/main.exe passes; dune runtest exits 1 with 24 of
269 registered tests failing, all pre-existing (none touched by
this census except test_tui7, fixed here): 5 compile errors
(test_provider_adapter/test_provider_responses record fields
async_/native, test_codemode2/test_codemode3 api_request type,
test_cli_wire3 record fields time_first_token/time_streamed),
1 link error (test_ut_ai16 references Str, not in test/dune
libraries), 18 runtime failures (test_tui_live, test_audit_headers,
test_provider_media, test_ut_config, test_server_seed,
test_cleanup, test_mcp_prompts, test_execute_tool,
test_model_tools, test_ut_core8, test_tui4, test_tui5,
test_slash_audit, test_server5, test_fps2 frame budget under
load, test_free_live, test_tui8, test_machine2 pty daemon).
These are stale-assertion/wiring debt from batches 18-20 union
merges, not census regressions; fixing them is next-batch work
(only docs + test_tui7 were in census4 scope).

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

- Gap batch 18: frame perf root cause (string-width range tables
  rebuilt per call; text_width 54ms -> 0.006ms, markdown frame
  9.7s -> 0.12ms) + FPS debug overlay (default off); session
  layout/tab strip/running footer, diff+dialog keybind dispatch,
  free-models order/detail, autocomplete alias row, variant
  preference persistence (state/model.json); catalog instructions
  state persistence, persistent timing filter, Google media
  outcomes, async capability channel; codemode catalog delta
  session feeding, Bun.file diff/mutation lock, fetch opencode
  headers, URL IPv4 normalization; server web shell snapshot for
  /doc fallback, asset follow watermark, config mtime
  invalidation, per-directory automation handler gate, stats
  SQL aggregation; cli deep settings/compatibility/capabilities/
  variants/request validation + api endpoint error shape; ai/core
  unit-test ports (realtime/speech, logging/fs-util/which/
  git-executable/kv/flag-service). Release v2.5.1-0.1.2.
- Gap batch 19: panel data refresh, ACP permission previews
  (tool_name/tool_input/diff), artifact manifest snapshot/inline/
  view/update; attribution wiring, config watcher in serve,
  api/reload error shapes per class; tool.async/native
  declaration fields + hosted native declarations, instruction
  epoch advance on compaction, collect-incomplete wiring;
  free-limit notice + Go upsell once/day, assistant footer
  duration, tab overflow/marquee/hover-close, sidebar Context/
  MCP feeding, footer usage, favorite ctrl+f, knight-rider
  (YOYO) spinner; strict UTF-8 decode/sanitize (notty crash on
  truncated sequences), codepoint truncation, SSE typing 60fps;
  server asset unchecked retry/backoff + automation race guard +
  stats SQL pure layers, web assets route; ai/core unit-test
  ports (media/transcription/video/promise, state-group/
  session-view/shared-schema); audit6 full runtest green,
  conformance 461 cases. Release v2.5.1-0.1.3.
- Gap batch 20 + user-test fixes: JS TUI plugin host loading
  (system bun/node subprocess, setup/dispatch/cleanup, slot
  claims recorded), knight ticker 40ms per-frame, duplicate spinner
  removed, upsell prompt restore decision, tab drag reorder,
  metadata Build auto, sidebar refresh; long-session frame
  cliff fixed (cache clear-all at 1024 messages -> oldest-first
  eviction, windowed transcript; 5000-message frame 207ms ->
  ~2ms); config watcher in TUI + domain reload rebuild,
  401/health cause shapes verbatim, pair error stacks; server
  asset follow event-driven wiring, automation generation guard
  in tick, stats main SQL; codemode per-job diff collector,
  global file-mutation lock, fetch prompt_wake; plugin/MCP
  async/native declaration read-in, fork instruction epoch
  seeding, no run header on unknown model; ai/core unit-test
  ports (openai-freeform pure layer, session-archive/list,
  state-group nested/batch, session-view wiring); audit7
  conformance 461/461, tui_wiring/server2 tests fixed;
  full-screen 1:1 fix (sidebar alignment, tabs persistence,
  title generation, footer duration/tps, MCP feed, home
  centering) from user screenshots.

## Remaining: A. Basic functionality still missing (priority)

User directive 2026-12-17: finish basic functionality first,
optimization after. The batch-17 A-list items 1-11 are cleared
(panel refresh, variant persistence, catalog instructions
persistence, async declaration channel, diff/dialog keybinds,
JS TUI plugin loading, server /doc+asset follow, ACP previews,
artifact manifest, codemode locks/fetch wake, config deep
validation, free dialog/upsell/autocomplete). What remains:

1. JS TUI plugin depth: JSX slot render cannot cross the host
   process (claims recorded, render stays in host); dialog
   confirm/prompt/select resolve undefined (no blocking UI
   return path); data/client/renderer are proxy stubs; storage
   is host memory, not persisted; plugins load on toggle
   activate, not automatically at startup; plugin slash/palette
   commands not yet dispatched from the TUI command table.
2. Pure layers not yet wired: Ai_freeform resolve/parse/grammar
   into provider_responses/runner (custom_tool_call still raw
   string input; needs registry freeform field + capabilities
   feeding); session-view execution terminal caller (runner
   end-of-turn); session archive durable-event counts;
   session-list cursor pagination live coverage.
3. Server depth: asset follow is synchronous (original
   per-session pending queue + drain fiber); unchecked retry
   covers decode-failure only (original also file-uncheckable);
   placement/environment cold-hot not split, backoff constant;
   stats activity/models/tools still memory-aggregated (main
   totals SQL, with memory fallback when DB does not back all
   sessions); original web frontend JS bundle not embedded
   (/_assets/* shell snapshot only, recapture on original
   upgrade); automation watch-expiry/demote in-flight races.
4. Codemode/MCP/ACP/artifact depth: fetch compaction_wake only
   where serve registered an executor (TUI/run fetch has none);
   diff collector changed-notify to UI not wired (final
   metadata.files only); ACP completed tool_call_update
   withCompletedDiffs not done, preview derived from input/disk;
   artifact non-local providers, update complete flag,
   destination pin, bindings/crons deep schema; plugin check
   git/pinned outdated semantics approximate.
5. TUI depth: diff base remote search debounce + per-location
   memory, snapshot-exact turn diff, split gutter/word
   highlight; terminal theme palette mapping, checkpoint/
   replay, entry title updates; vertical tab rail drag,
   close-hold; shift+letter keybind matching (event key string
   is plain "G", binding "shift+g" never matches, so diff.last
   only fires on End today; test_tui7 covers End); upsell
   subscribe resubmit; thinking activity/
   exploration outer grouping; opened-dialog content not
   rebuilt on panel refresh.
6. CLI/config depth: SyntaxError detail wording not replicated;
   domain reload does not re-run plugin transforms; config
   watcher is 500ms polling; UnsupportedContentType judged by
   non-JSON body (no content-type header); pair stack frames
   generic, not per-error-point line-exact; some internal/
   platform env vars not behavior-verified.
7. Provider depth: fork epoch at-boundary delta folding
   approximated (parent current values; copied_seq approximated
   by message count); instruction epoch seq approximated by
   event max seq; collect-incomplete production-wired only for
   ElevenLabs timestamps speech; hosted native non-Responses
   declaration assembly limits; Mantle/Gemini/Bedrock/media
   recorded approximations; speech/transcription/video HTTP
   end-to-end tests unported.
8. Original unit tests: only a subset of 624 ai+core files
   ported (~169 core files unreferenced in replica tests, ai
   exports/testing/image/loop/promise-api/surface/provider and
   provider/ subdirectories largely unported); continue
   ut-ai/ut-core batches.
9. Deferred by user for 0.1 (basic but 0.2 scope): true iroh
   QUIC native binding; cross-compilation/signing/notarization/
   multi-platform release; B-prototype uSockets+BoringSSL
   no-bun fingerprint host. No embedded dependencies ever.

## Remaining: B. Optimization / fidelity (after basics)

- TUI frame cost is now ~0.3-2.6ms steady-state (100-5000
  messages) and knight/stream run at 40ms/60fps; remaining
  fidelity: syntax highlighting tree-sitter exactness (multiline
  comments/template strings), dim/strikethrough styles notty
  lacks, knight trail alpha tint approximation, panel refresh
  full build_data cost, dialog dimming of uncolored segments,
  hover motion (notty Press/Drag/Release only), graphics
  geometry (kitty file transport, sixel cell scaling).
- Protocol edges: proxy CONNECT in mcp_remote/catalog/web,
  HTML entity table, Photon-identical image resize, YAML edges,
  URL IDNA subset, V8 heap-dump shape, stack-trace frame
  exactness beyond probed cases.
- Effect Schema ParseError tree wording, Schedule cron timezone/
  TestClock, Hash.sha256, schema rejection wording.

## Remaining known gaps (detail, pre-batch-14 wording kept for reference; superseded where batches 14-20 above say cleared)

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
