# Gap audit (2026-12-17, updated through gap batch 27 + user-test fixes)

Full-surface census of `lib/*.ml` (251 modules, ~271k lines, 335
test files, ~103k test lines, 333 registered in test/dune;
test_perm.ml and test_proto.ml exist but are not yet in
test/dune)
for stub/TODO/FIXME/not-implemented/
not-wired/approximation/subset markers (excluding the bundled
catalog snapshot and generated completions), cross-checked against
the original source read as plain text and the section reports of
gap batches 5-27 plus the user-test fix lines. Marker search finds
no TODO/FIXME (only hit is the home placeholder suggestion
"Fix a TODO in the codebase") and no command stub.
Conformance vs the original v2.5.1 binary: 461/461 cases verified
byte-identical (stdout+stderr+exit code) in the batch-20 audit
line, all 46 help entries identical. Census6 rerun (2026-12-17,
batch-23 HEAD, under parallel batch-24 load): first run
334 pass/127 fail was invalid - /tmp was 100% full so the
harness mktemp workdir writes failed (orig timeouts, ours
exit 2), and root-help-bearing cases differ by the user-ordered
internal-version line in root --help (verified single-line
diff). Rerun with TMPDIR in the worktree and a wrapper stripping
only that suffix: 451 pass/10 fail. The 10 (auth-login/
session-delete/session-export/auth-export/mcp-auth unknown,
run-agent-unknown, machine-update x2, api header/shape stack)
are original-side hangs in current machine state: manual
recheck shows the original timing out (exit 124, service
connection) where the replica errors immediately with the
expected wording; run-agent-unknown rechecked identical.
No new byte diff found; rerun idle for a clean 461 figure. Releases v2.5.1-0.1.0 through
v2.5.1-0.1.10 published (batch 26, 322 test files);
batch 27 (333 registered tests + test_perm/test_proto
unregistered, internal 0.1.11 in --help) integrated at
census10, release pending push
(opencode-fast-linux-x64, no binaries in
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
behavior ~96% (conformance 461/461, 46/46 help, 217/217 protocol
routes with handlers, free-model inference, screenshot-driven TUI
fixes through full-screen sidebar/tabs/footer, resize follow
incl. dialog/mini, prompt soft wrap + cursor row/col +
shift/ctrl/alt+enter newline, async startup + catalog decoded
cache, 429 upsell crash fix, sidebar Todo/Limit/Context
feeding, transcript scrollbar geometry + palette scroll
commands, glibc 2.35 floor for Ubuntu 22.04, async slash/
startup (first frame ~0.9s -> ~0.13s, /models ~0.5s ->
~0.03s), cursor geometry + prompt footer single row,
permission dialog 1:1 presentation, home/sidebar/dialog/
palette detail alignment), deep semantic
coverage ~89% (only a subset of the original 624 ai+core
unit-test files is ported and the pure-layer/wiring gaps in
section A remain).
Full runtest evidence: census5 (2026-12-17) 269 ok of 284
registered, 7 failures (3 compile: test_run_cmd metadata,
test_provider7/test_provider9 freeform; 4 runtime:
test_system_prompt, test_mcp_prompts, test_machine_mux,
test_tui9), down from 24 at census4. Batch 24 fix line cleared
all 7 (record-field fills, question-guidance assertion aligned
to batch-22 restore, DiffBaseDialog navigation no longer
re-searches, machine_mux merged-stream order, mcp_prompts
async wait budget). Census7 full-runtest rerun at batch-24
HEAD (302 registered, dune runtest --force, 13m35s under
parallel load, exit 1): 297 ok, 5 failures, all deterministic
on rerun and all batch-24-adjacent stale assertions/regressions
for the next fix line: test_server_gap (automation gated
expected 403, actual 400), test_session_deep (form empty
fields expected "Form must have at least one field", actual
Missing key at ["fields"][0] from cli10 deep-union wording),
test_cohere_embed (unsubscribe expected 204, actual 400),
test_server2 (missing data envelope), test_audit5 line 92
(home footer path column moved by batch-24 sidebar/scroll
layout). Census7 also verified
dune build bin/main.exe passes (--help shows opencode-fast
0.1.8) and objdump highest GLIBC_2.35. Batch 26 fix line
cleared the census7 5. Census9 full-runtest rerun at
batch-26 HEAD (321 registered + test_perm unregistered,
dune runtest --force, 31m53s under parallel batch-27 load,
exit 1): 309 ok, 12 failures. Compile (5, stale test
signatures): test_tui_dialog (Leader_pending now takes a
deadline argument), test_tui_wiring (usage_of_session now
returns a triple), test_tools2 (artifact record gained
visibility/destination/manifest/server_files/receipt),
test_provider11 (transport error retained_body renamed in
the ut-ai22 retention union), test_fix24 (diff_branch_search
now returns a result). Runtime (6): test_tui_live:132,
test_tui_app:315, test_audit5:88, test_tui16:71 assertion
failures (batch-26 TUI geometry/detail changes, stale
expectations or regressions to triage), test_mcp2 remote
pooled connected, test_fps2 5000-message frame 67.65ms
over the 16ms assert under load (load-sensitive).
test_tui18 hung over 14 minutes in its JS plugin host
under load and was killed (signal TERM) to let the run
finish; counted as the 12th failure, needs an idle rerun
to classify. Census9 also verified dune build
bin/main.exe passes (--help shows opencode-fast 0.1.10)
and objdump highest GLIBC_2.35.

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

- Gap batch 21: freeform wiring into Responses/runner (custom
  tool lowering/replay/stream fragments) + ai unit-test ports
  (image-sizing/endpoint/media-input/auth); core unit-test ports
  (command/repository/storage-failure/tool-todo); fork epoch
  at-boundary delta folding, image/transcription collect-
  incomplete, hosted native key strictness, media e2e; JS plugin
  slash/palette autoload, session.tps toggle, onboarding dismiss
  persistence, tabs scope global/cwd, workspace label
  (Personal / OpenCode); server asset follow queue, stats
  activity/models/tools SQL, web-ui assets (ETag/304/CSP),
  automation expire sweep; cli config entry validation, full
  debug-config encode, OPENCODE_CONFIG/filewatcher env gates,
  api payload errors, mcp logout stack; codemode diff progress
  (changed notify, 100ms throttle), compaction wake in TUI/run,
  ACP completed diffs, artifact bundle/pin/snapshot; window
  resize follow (SIGWINCH via notty Winch table); internal
  version in --help. Release v2.5.1-0.1.5.
- Gap batch 22: full-runtest debt cleared in three fix groups
  (compile/link record fields, stale counts/descriptions,
  config entry drop, knight live footer, question guidance,
  tab mouse scope, frame cache, pty daemon exec, free catalog
  refresh, openai package route); async TUI startup (MCP/
  plugin/update off first frame, home footer plugin failures);
  mouse-below-tab-strip List.nth crash + negative-index audit +
  free-limit error type for upsell (429 no longer crashes);
  shift+letter keybind matching, plugin dialog round-trip +
  slot text, diff base search, terminal palette; chat freeform
  custom tools + plugin/MCP freeform declarations; payload
  field schema wording, CLI config content/TTFD/SIMULATE/FFF
  env gates, Bun SyntaxError wording; serve SSE tool progress,
  session-view execution wiring, asset unchecked categories,
  web brotli variants; ai/core unit-test ports.

- Gap batch 23 + user-test fixes: reference guidance wired into
  system prompt before skills + file-mutation/ripgrep test ports;
  custom_tools for Alibaba/Meta/xAI Responses, native header +
  itemId replay (Mistral/Cohere function-only verified); codemode
  progress on inner start/settle with input cap, ACP child
  projection + load replay, artifact publish_input manifest/
  serverFiles/visibility/destination/receipt; ai unit-test ports
  (image-detail/missing-tool-input/empty-tool-choice/
  error-retention) + native media detail + named tool-choice
  validation; catalog decoded Marshal disk cache (cold decode
  14.8s under load -> warm 0.48s), async server plugins,
  remaining slot anchors, editor suspend/resume; server turn
  events on SSE bus, web disk bundle (OPENCODE_WEB_DIR),
  artifact non-local providers; cli payload field wording (228
  probes verbatim), plugin inventory env merge, error
  status/retryAfter passthrough; resize refresh gaps (full
  repaint on size change, plugin dialog resize, mini live
  winsize + idle repaint); prompt textarea soft wrap (word wrap,
  long-URL hard break, CJK double width) + cursor row/col +
  visual-line up/down, shift/ctrl/alt+enter insert newline
  instead of submitting. Release v2.5.1-0.1.7.

- Gap batch 24 + user-test fixes: census5 7 full-runtest
  failures cleared (see evidence above); core unit-test ports
  (database 0600, llmgateway headers, session-remove
  permission settle, session-wait awaitIdle via new
  session_execution drain registry, rpc-handler-errors,
  codemode diffs) + Permission.reject_session wiring; ai
  unit-test ports (media entrypoints, error retention
  body/http/cause across parsers/transport, Google
  Interactions images + queued poll, image jobs, keyless
  auth, provider packages) + media route/settings/native
  feeding (azure/cloudflare/vertex/alibaba baseURL, api-key);
  provider Meta runner main routes (meta/responses/messages/
  chat, META_API_KEY, hosted validation), image detail
  session native feeding, instruction delta notice
  persistence for fork/revert rebuild; server turn publisher
  cost (provider cost authoritative else catalog tier pricing)
  /snapshot files/credentialID/pre-output retry/inbox
  enqueued+delivered, artifact receipt/authorize order,
  asset CHECK_TIMEOUT (10s, unchecked not absent, draft row
  preserved); cli payload deep unions (attachments, Form.Field
  six variants, Permission.Source), session generate 503
  (excess fields stripped, agent-not-found, gateway message
  verbatim), oauth-complete order, websearch
  provider_required structured errors, plugin/mcp JSONC
  span edits preserving comments, SIMULATE catalog-empty +
  outbound denial, FFF/ripgrep fs_search indexer; TUI slot
  resolver (structure.ts) + JSX layout/style in JS host,
  plugin dialog confirm/prompt/select/alert + setup queue,
  keymap bind layer mode/priority/target, diff-base 150ms
  debounce/loading/error, terminal palette OSC 4/10/11
  set/query/reset to pty child; sidebar Todo/Limit/Context
  percent/title fallback feeding + open-state preserved on
  refresh, MCP collapsed active/errors wording; transcript
  scrollbar geometry fixed (thumb was landing in prompt area)
  + palette Page/Line/Half-page/First/Last/Toggle-scrollbar
  commands (scrollbar default off matches original); glibc
  floor 2.35 for Ubuntu 22.04 (local fmod/__isoc23_strtol
  shims for the two 2.38 symbols from the prebuilt OCaml
  runtime, release/build.sh objdump gate, no downgrade build,
  no embedded dependencies).

- Gap batch 25 + user-test fixes: absurd terminal size stack
  overflow fixed (Colab web terminal reporting tens of thousands
  of rows/cols: clamp 2000x1000 only, 20x5..500x200 and 4K/8K
  character grids render as-is, 0/negative clamp to 1;
  tail-recursive frame map, balanced vcat/hcat, frame height
  window); rgb channel out-of-range crash fixed (tool output
  ANSI with non-numeric/colon/256-color/over-255 channels
  clamped 0-255 end to end: SGR parse, theme rgb/tint, pixel,
  palette OSC, plugin colorCode) + autocomplete overlay
  rendering (absolute over prompt, prompt bottom border and
  cursor no longer jump while typing); core unit-test ports
  (session-remove interrupt/form-cancel/awaitIdle order,
  bus-unpersisted, plugin identity/session-list, session-log,
  permission-assert) + Session_execution interrupt/settle/
  Deleted hooks, Background_jobs.cancel_session, global
  session environment; ai unit-test ports (google/seedance/
  minimax/openrouter video bodies/status/result decode,
  sanitize lone-surrogate, package-paths video slice); cli
  session create variant:"default", DRIVE manifest resolve/
  validation, FFF loose LCS scoring, integration activation
  timing (catalog integrations only after server plugins);
  provider Meta messages hosted replay (server_tool_use +
  typed result blocks, metadata_key meta), media job ops
  (image start/status/result/cancel, video cancel), Files API
  upload/download/delete + credential-stripping redirects;
  wire codemode extension rows/metadata (fetch/agent/llm/
  Bun.write/file/glob/delete) + progress, ACP child live emit
  + replay files/compaction/200-page pagination, artifact
  bundle assets/server_files split; server fresh-assistant
  (post-output) retry in cli, plugin session.retry hook
  consulted (refuse/delay), precise credentialID via route
  resolve + compaction credentialID, JS artifact providers
  registered; TUI sidebar fold persistence (storage view
  files), MCP row click to DialogMcp/failed detail, sidebar
  scrollbox + thumb, session.panel composition (split/
  fullscreen, claims in panel surface), dialog centered +
  live clear/set during open, leader timeout/cancel/suffix
  keys. Census7 full-runtest 5 stale failures were cleared
  in batch 26 (see below); batch 25 did not rerun full
  runtest.

- Gap batch 26 + user-test fixes: census7 5 full-runtest
  failures cleared (blob id format Blob.ID regex, prompt
  footer single centering, space unsubscribe string array,
  stale form/automation/import payload expectations,
  test_tui_notty Leader_pending match); core unit-test ports
  (verbosity defaults + Responses text_verbosity, plan
  execute.after file-block wording, internal-flag gated-tool
  snapshots, config project overlay, repository-cache
  ensure/throttle/lock, bus session routing) + new
  verbosity/repository_cache modules; ai unit-test ports
  (tool-history, Responses conversation-lowering,
  anthropic thinking-binding defaults + required betas,
  bedrock Mistral tool-id projection, compaction-websocket
  wire/fold/replay, open-responses untyped error envelope);
  provider video download auth + cross-origin credential
  stripping, Google Files resumable upload/download/delete,
  transcription (AssemblyAI queued) and speech job ops
  (Unsupported where original is stream-only), provider12
  image-job/Files block restored after ut-ai23 merge loss;
  cli DRIVE SimulatedProvider backend WebSocket (handshake/
  llm attach/chunk/finish, OpenAI chat SSE route, tool
  attach/update/finish/fail state machine) + FFF DP optimal
  alignment scoring (boundary/camel/consecutive bonuses);
  server compaction session.retry hook consulted, JS
  artifact reload registry auto-refresh, shared sign-in
  auth resolution (identity No_auth + Identity_token,
  shared connections order); TUI panel render input/focus
  events, dialog fit/tight, leader config validation,
  JSX Show/For/Switch reactive re-render; cursor geometry
  unified with render (home/session strip/padding/centering,
  prompt footer status/file same row, bottom border fixed
  while typing), Getting-started card click tolerance +
  connect/dismiss, device-code poll time-gated (no sleep
  freezing the main loop; c/enter/esc/click verified);
  form asks presented as TUI dialog (websearch provider
  selection no longer dead-waits on cooked stdin), websearch
  permission.assert, curl transport stdin EOF
  (close-on-exec pipe ends); slash/startup latency async
  (refresh off the draw path, catalog decode deferred off
  first frame, git diff scan 1s TTL cache; first frame
  0.87-1.0s -> 0.11-0.16s, /models 0.5s -> 0.017-0.035s,
  frame height verified equal to terminal height at
  40x12..200x50); detail alignment vs original tmux
  same-size (home update row/centering, sidebar title
  char-wrap + Getting-started card geometry, dialog
  centered initial selection + footer secondary grouping,
  command palette category order + missing commands +
  Suggested conditions, free-limit reset time, Go upsell
  art/URL/button geometry, permission dialog 1:1
  SessionQuestion presentation per action with
  Allow once/Always allow/Reject + reject feedback for
  child sessions, embedded in session layout).
  Internal 0.1.10 in --help, glibc floor still 2.35
  (objdump verified at census9).

- Gap batch 27 + user-test fixes: core unit-test ports
  (model-free disable/speed, provider package_name/loadable/
  uses_api_key_auth/oauth_token_key, credential-refresh,
  network-guard loopback, preload OPENCODE_TEST_HOME XDG
  isolation, location-missing-project) + new network_guard;
  ai unit-test ports (deepinfra-images multipart edit,
  azure messages cache policy, bedrock thinking-binding
  defaults, minimax, xai-images http overlay,
  digitalocean cache usage); TUI palette setting:* search
  entries + Settings locate, Go upsell animated rings
  (go-upsell-art formula, still frame when animations off),
  permission edit diff split/unified per diffs.view,
  form asks as FormPrompt footer replacement (field tabs,
  Submit review, validation); server app.console overlay,
  service.restart/location.reload wiring execution with
  toasts, bus session routing on SSE feed (scoped
  subscriptions, moved dual delivery); ACP child internal
  text/tool projection (depth/title/scoped toolCallId,
  permission/elicitation prefixes), repository-cache
  wired into Reference service (hourly polling),
  internal-flag tool registry rebuild on snapshot change;
  provider thinking capability override
  (supportsThinkingBlockBinding catalog/config, Anthropic/
  Bedrock/Mantle/Meta/Vertex) + Responses WebSocket
  transport (channel/observer/continuation checkpoint,
  per-session bun WS host pool, sticky HTTP fallback);
  cli simulated tool registry wiring (codemode catalog +
  direct, generation expiry wording), DRIVE frontend ui
  endpoint (capture/state/snapshot/matches, input
  injection), live catalog refresh applied in-process
  (new upstream models appear without restart);
  /sessions dialog 1:1 (root/unarchived/updated desc/
  limit 50, Today/date grouping, current-directory scope
  + ctrl+a all projects persisted, substring search +
  exact ses_ id, ctrl+d two-step delete, ctrl+r rename
  selected, pin when tabs off, serve-created sessions
  persist to DB); ghost bands fixed (nested SGR reset
  dropping outer bg, frame filled rectangle, no default-bg
  cells), home idle FPS (marquee 80ms tick, debug FPS
  60.6fps/2.1ms measured), top tab click switching
  (persist outgoing, materialize target, per-tab draft,
  shared hit/render geometry); protocol recording diff
  vs original (Code Mode catalog segment restored by
  reusing prepared request, title/generate requests carry
  no tools/max, reasoning_details dedupe vs scalar);
  model list from Model.available order with Favorites/
  Recent sections + connection refresh + theme from
  settings (selected-row color follows theme); /connect
  logic aligned (catalog key/env merge, openAfterSignIn,
  MCP autoConnect, live credential sync); census9
  12 full-runtest failures cleared (stale signatures,
  permission/footer geometry assertions, plugin host
  deadline, fps min-batch). Internal 0.1.11 in --help.

## Remaining: A. Basic functionality still missing (priority)

User directive 2026-12-17: finish basic functionality first,
optimization after. The batch-17 A-list items 1-11 are cleared
(panel refresh, variant persistence, catalog instructions
persistence, async declaration channel, diff/dialog keybinds,
JS TUI plugin loading, server /doc+asset follow, ACP previews,
artifact manifest, codemode locks/fetch wake, config deep
validation, free dialog/upsell/autocomplete). What remains:

1. JS TUI plugin depth: slot resolver + JSX layout/style +
   dialog confirm/prompt/select + bind layer done batch 24,
   panel render input/focus events + dialog fit/tight +
   leader config + JSX Show/For/Switch re-render done
   batch 26, but JSX is not true Solid/OpenTUI (2Hz tick
   re-render approximation, no fine-grained reactive/mouse/
   focus/animation, width approximate), panel in-panel
   key/mouse focus is a state bit only, dialog show custom
   JSX is text+ok, dialog fit wired only for connect oauth
   views (as in original), select action side/group +
   search debounce missing, bind target focus identity /
   reactive enabled incomplete, leader config reads tui.json
   only; data/client/renderer are proxy stubs; storage is
   host memory, not persisted.
2. Pure layers not yet wired: none known (par113 wired session
   archive/unarchive durable events + session-list cursor
   pagination live coverage, dual-serve v2.5.1; par114 aligned
   session Info wire key order to PublicSessionInfo — location
   last, after subpath/metadata/permissions/revert; par115 fork
   inherits permissions, subdir create carries subpath, HTTP
   import preserves agent/model/cost/tokens/metadata/permissions
   with location/project resolved from the payload location).
3. Server depth: placement/environment cold-hot not split,
   backoff constant; stats SQL memory fallback when DB does
   not back all sessions; original web frontend JS bundle not
   embedded (shell snapshot + OPENCODE_WEB_DIR disk bundle,
   recapture on original upgrade); automation demote in-flight
   races; turn publisher fresh retry + session.retry hook +
   precise credentialID done batch 25, compaction retry
   hook + artifact reload auto-refresh + shared sign-in
   auth done batch 26, remaining: retry wait
   uninterruptible, artifact reload listener single-slot,
   shared sign-in required status via experimental_status,
   wake assistant message lacks
   credentialID/cost/snapshot/files fields; asset candidate
   scan serial per draft (original concurrent), home/placement
   timeout approximate.
4. Codemode/MCP/ACP/artifact depth: plugin check git/pinned
   outdated semantics approximate; codemode background/
   resumed progress (extension rows/metadata done batch 25,
   Bun.file row counted per read vs original open row); ACP
   child live internal text/tool projection + depth/title
   (status emit + replay files/compaction/pagination done
   batch 25); artifact Console receipt always None,
   local read unavailable (original local has no read).
5. TUI depth: snapshot-exact turn diff, split gutter/word
   highlight; terminal checkpoint/replay, entry title
   updates; vertical tab rail drag, close-hold; upsell
   subscribe resubmit; thinking activity/exploration outer
   grouping; opened-dialog content not rebuilt on panel
   refresh; diff-base search still synchronous git (loading
   two-stage tick drawn); sidebar fold persistence/MCP click/
   scrollbox done batch 25, remaining onboarding
   connected-provider approximation,
   revert boundary not fed to context/todo; catalog cold
   parse once
   per day/upgrade, async server-plugin window may miss tools
   on immediate submit (catalog decode deferred batch 26:
   /models may briefly show empty then fill, file_candidates
   directory walk uncached); Personal workspace from
   credential orgName only, no real-login pty verification;
   form asks render as FormPrompt footer (batch 27;
   mini form path unverified, no mouse row/tab clicks);
   device-code token HTTP still synchronous
   (poll time-gated batch 26, single poll can block on
   network hang); Suggested Switch-session depends on
   loaded history, permission diff lacks syntax
   highlight/long-line wrap, permission expanded only
   widens body cap; console log lines fed explicitly
   (no stderr capture); test_perm.ml/test_proto.ml not
   yet registered in test/dune.
6. CLI/config depth: domain reload does not re-run plugin
   transforms; config watcher is 500ms polling;
   UnsupportedContentType judged by non-JSON body (no
   content-type header); pair stack frames generic, not
   per-error-point line-exact; DRIVE manifest + Simulated
   Provider backend WebSocket done batches 25-26, remaining:
   simulated tool registry + frontend ui endpoint done
   batch 27, remaining: headless renderer still serves
   visible TUI frame, snapshot/state elements approximate,
   control queue limits partial; FFF DP
   scoring done batch 26 but no frecency, empty-query order
   approximate; session variant:"default" done batch 25;
   verbosity hook not covering compaction/generate/title
   paths, config overlay no watcher hot pickup,
   reference publish no-op (reference.updated not sent
   to serve SSE), background ACP child updates after root
   turn dropped.
7. Provider depth: instruction epoch seq approximated by
   event max seq, reference delta persistence approximate;
   hosted native non-Responses declaration assembly limits;
   native header metadataKey approximation; Meta messages
   hosted replay done batch 25; instruction notice + system
   catalog text dual channel on delta turns; stream-mid
   error retention has body without http in some paths;
   Mantle/Gemini/Bedrock/media
   recorded approximations; thinking-binding capability
   override + Responses WebSocket transport done
   batch 27 (WS pool rotate/metrics/interceptor and
   non-OpenAI Responses routes remaining), Google Files
   no chunked resume/Vertex,
   transcription result lacks segments/words/native, media
   job ops not mounted as HTTP routes (ai-layer semantics,
   as image job); real provider HTTP live tests need keys.
8. Original unit tests: only a subset of 624 ai+core files
   ported (~160+ core files unreferenced in replica tests, ai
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
  cli passes form_state/kv_db into Mcp_wiring.create
  (workspace_id stays undefined for local locations, as in the
  original) and retry backoff is wired into lifecycle revive
  (par105).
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
