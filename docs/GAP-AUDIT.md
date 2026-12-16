# Gap audit (2026-12-17, audit2-stub)

Full-surface sweep of `lib/*.ml` (117 modules) for
`stub|TODO|FIXME|not implemented|not wired|later section|approximat|subset`
(excluding the bundled catalog snapshot and generated completions),
checked against the original source read as plain text.

## Cleared in this section

- `lib/cli.ml` `stub_command`: dead code, no callers — deleted.
  No command prints "is not available in this build" any more.
- `opencode acp --login`: was a stub error; now runs the auth login
  flow with no target/method/answers, exactly like
  `packages/cli/src/commands/handlers/acp.ts`.
- `opencode session import <url>`: was a stub error; now fetches
  http(s) URLs (`Failed to fetch session data: <status>` /
  `Failed to read session data: <cause>`, handlers/session/import.ts).
- `opencode debug heap-dump`: client now discovers the running
  background server (or `--server`), POSTs `/api/debug/heap-dump`,
  prints the returned path, warns when `--directory` was ignored,
  and maps 404 to the original "does not support heap dumps"
  wording. Server handler (`debug.heapDump`, handlers/debug.ts)
  validates an absolute `directory`, writes
  `heap-<pid>-<timestamp>.heapsnapshot` owner-only (0600) into the
  directory or the log directory, and returns path/pid/memory.
  Remaining difference: the file carries OCaml Gc statistics, not a
  V8 heap snapshot (no V8 in this runtime).
- Runner credential chain (`lib/runner_routing.ml`): Bedrock
  `Default_chain` and Vertex `Application_default_credentials` no
  longer fail at prepare. `lib/credential_chain.ml` implements:
  - AWS `fromNodeProviderChain`: env, SSO (cached token +
    federation/credentials), web identity (STS
    AssumeRoleWithWebIdentity), shared credentials/config INI
    (static keys, `credential_process`, assume-role via
    `source_profile` with SigV4-signed STS AssumeRole), ECS
    container metadata, EC2 IMDSv2.
  - Google ADC: `GOOGLE_APPLICATION_CREDENTIALS`, gcloud well-known
    file honoring `CLOUDSDK_CONFIG`, GCE metadata server;
    credential types authorized_user, service_account (RS256 JWT
    bearer), impersonated_service_account, external_account (STS
    token exchange, file/url subject token).

## Remaining known gaps (by area, other lines own most)

- Cleared in gap4-cleanup: stale "later segment" comments
  (acp/mcp/mcp_wiring/tool_edit/run_cmd/config), and `lib/repl.ml`
  (early invented session REPL) deleted; test_session now asserts
  the Session model directly.
- `lib/provider_cohere.ml`: native `/v2/embed` API not wired
  (chat compatibility base is).
- `lib/plugin.ml`: package exports-map resolution.
- Approximations: fuzzysort subsequence scoring (tui_dialog,
  tui_input), grapheme/terminal width (tui_util, tui_input),
  localeCompare bytewise (stats_debug), JS string semantics
  (stats_debug), repo.discover via rev-parse (worktree), UTF-8
  boundary (tool_grep). YAML frontmatter (anchors/aliases/merge
  keys, tags, js-yaml scalars, multiline plain/quoted, explicit
  keys), legacy config normalization diagnostics, and WHATWG URL
  redirect resolution were completed in gap4-cleanup; remaining
  YAML edges: complex mapping keys, sets/omap tags, and full
  timestamp timezone normalization.
- Session model subset: Session.t lacks projectID/location
  (session.ml, session_cmd.ml, session_store.ml); subset sqlite
  schema bootstrapped under the full migration journal
  (sqlite_store.ml, store_wiring.ml).
- Deep semantics tracked by parallel lines: formatter subsystem,
  MCP prompts/resources/elicitation, PowerShell shell analysis,
  session deep handlers (fork/move/compact/revert/form/inbox),
  v1 migration projection, TUI per-screen rendering, codemode
  sandbox confinement, machine link WebSocket/Noise, generate/
  voice/space/pty sockets.
