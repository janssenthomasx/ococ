# Gap audit (2026-12-17, updated through gap batch 7)

Full-surface census of `lib/*.ml` (161 modules, ~162k lines, 159
tests) for stub/TODO/FIXME/not-implemented/not-wired/approximation/
subset markers (excluding the bundled catalog snapshot and generated
completions), cross-checked against the original source read as
plain text and the section reports of gap batches 5–7. Marker
search finds no TODO/FIXME and no command stub: the only
"not implemented" notes are the MCP 2026-07-28 protocol revision +
pooling, codemode LostNative/session-unload/snapshot-hooks, and
message variants not yet in `Message.t`. Conformance vs the
original v2.5.1 binary: 380/380 byte-identical (stdout+stderr+exit
code; see the header of `conformance/run.sh` for the probed diffs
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

## Remaining known gaps

- Official free models: wiring, companion requests and system
  prompts audited aligned; real inference is the success criterion
  and is tested only after completion (designated free model
  first, never big-pickle for testing, compared against the
  original binary under identical conditions).
- CLI handler errors: probed diffs recorded in the
  `conformance/run.sh` header — original stack traces missing
  (mcp logout, plugin check/update, service get/set/unset unknown
  key, session import missing file); `session list --max-count
  0/-1` accepted here, schema-rejected in the original; `stats
  --limit` overflow wording; `run --agent <unknown>` validation
  order vs model resolution. State/network surfaces (api,
  upgrade, machine remove, stats content) not conformance-covered.
- Tools: skill/wait/cancel/env-secret and namespace tools
  (opencode.*/machine/automation/artifact) have no leaf
  implementation and are not in the registry; question/subagent/
  websearch host hooks are not wired in cli (form UI, child
  session start, search provider choice), so calls settle with
  the unavailable/cancelled wording; websearch integration switch
  and the model parameter (patch vs edit/write hiding) are not
  fed from cli; subagent description lacks the
  available-subagents context hook and wait/join variants.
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
  limits/active time across resumes, snapshot refusals). Replay
  re-executes the program, so non-deterministic programs can
  diverge; LostNative, session unload/trim blob store and
  snapshot hooks are not implemented; cli has not wired program
  suspend or durable shell phases into the execute tool yet;
  fetch has no permission/redirect per-hop checks; Bun.file size
  is 0, Glob scanSync errors, URL parsing is a subset.
- Media: AttachmentPaths (stored blob path/storedFile) not fed by
  the runner; PDF needsPassword R6 hardened hash not implemented
  (R6-encrypted PDFs treated as openable); alibaba/cohere/mistral
  packages still route through generic OpenAI Chat in the runner
  (native adapter shapes ready, route switch pending); session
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
- TUI: dialogs/panels/toast/image are cell-exact notty; remaining
  differences are the rgba backdrop dimming (notty cells have no
  alpha), mouse hover/click event layer, kitty/sixel image
  protocols (halfblock only), media:/http(s) image sources
  needing client bytes, pair/highlights/shell scrollbars and
  sticky scroll, OSC8 link marks, select-dialog line model,
  usage structured rows approximated from flat lines, rename
  prompt input box, legacy (new-designs off) footer variants;
  open data comes from the local store, not server sync; usage
  Console limits not fetched live; connect sub-views not rendered
  per screen.
- Server/machine/pty: mux pty/mcp/forward channel classes not
  done; iroh carrier/relay policy and link persist/hibernate/
  resume done (no native @number0/iroh QUIC binding, so listen
  answers "no Iroh build for this platform" and links stay on
  WebSockets; experimental.machine_relays config not fed to
  configure_relays; replacement-server handoff feeding needs cli
  serve wiring); persistent pty runs in the external daemon
  (protocol v9, ownership, handoff ticket, pipe processes; VT
  model is physical lines; shell registry not moved to pipe);
  generate speech is non-streaming, video provider-specific
  fields/blob storage unfinished; single-threaded server/runner.
- MCP: elicitation form ask not wired to the real Form
  service/TUI; list_changed relists synchronously on next read;
  markdown/config command execution not wired into sessions;
  2026-07-28 protocol revision and pooling not implemented.
- Protocol details: Responses hosted tools, Gemini continuation,
  Bedrock Mantle unfinished; proxy CONNECT handling in
  mcp_remote/catalog_fetch/web paths not fully fixed; HTML entity
  table subset; image resize bytes not Photon-identical; YAML
  edges (complex mapping keys, set/omap tags, full timestamp
  timezone normalization); WHATWG URL IDNA/IPv4 host
  normalization; message variants location-switched/skill/shell
  decode to an error (not yet in Message.t); heap-dump is OCaml
  Gc statistics, not a V8 heap snapshot.
- Original unit tests: 624 ai+core test files, only a subset
  ported (Effect/HTTP harness and cassette-style tests remain;
  generation/adapter ports use a virtual clock / injected send).
- Release: channel/version/target/pack/install shapes aligned;
  current-machine target only, no cross-compile/signing/Homebrew/
  scoop; not published to the original npm/opencode.ai update
  channels; install download still needs
  OPENCODE_RELEASE_BASE_URL + latest.txt, no progress bar;
  lib/release.ml not wired into cli (channel/version still
  hardcoded latest/2.5.1).
