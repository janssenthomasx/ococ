# cli gaps

- Differential: 614 cases, 11290 canonical lines, full
  0 diff with oracle at default CLI_FIX=/tmp/clifix
  (AB7-S1/S2/S3 added ab7-debug-config-empty/file,
  ab7-debug-agents-empty/config, ab7-heap-dump-server/-dir, ab7-auth-list/-json/-env, ab7-auth-login-* (6), ab7-auth-logout/switch-* (4);
  gate-* cases are host-tool dependent under other PATHs;
  native link needs split-asm chunks + SA_HEAP_BYTES 1.9GB
  on this VM)
  (whole native, SA bear-bin-bce7ff5; oracle = real lib/cli.ml +
  242-module closure, 8 effect stubs in tests/oracle_src/,
  deterministic clock/rand patches in tests/build_oracle.py;
  driver forks+execs per case with exact env). Runner:
  tests/run_cli_diff.sh. The Kit-era stub oracle (~170 *_stub.ml
  files) and run_cli_objdiff.sh are superseded; stub files remain
  in tree unused.
- Ported surface (src/cli.sla): all 54 help texts verbatim,
  parse_spec (global/local flag validation, arity table, duplicate
  and choice/int validation), help/version scanning, completions
  precheck, parent dispatch, print-logs (timestamps, run ids,
  redaction, log-file mirroring), deps gate, env gates, full
  command dispatch (run/mini/auth/login/models/session/debug/acp/
  stats/service/serve/mcp/plugin/upgrade/uninstall/api/reload/
  machine/pair/root) with every path that exits at parse, help or
  validation level modeled exactly, including handler error
  frames, server-connection error rendering, service config
  get/set/unset against the scripted fs, and machine client
  gating (standalone/disabled/machines-flag/explicit-server
  health probe).
- POSTPARSE boundary: paths that proceed past validation into
  context loading or execution (config/catalog/agents/plugins/
  store/discovery, TUI, run turn execution, auth flows needing a
  server or interactive terminal, serve/upgrade execution,
  machine API calls after a successful health probe) print a
  `POSTPARSE <name>` marker and return 0 in the SLA model; the
  case set excludes them. AB7-S1 ported the debug config
  context-load config-entries path (discover_sources +
  global/explicit/direct/project/content entry collection +
  config_entry_json + debug_config_output, with db/catalog
  cache/discovery-probe side effects modeled in the scripted
  host; catalog marshal cache filename is the bundled-catalog
  hash). AB7-S2 ported debug agents (agent crate builtins +
  apply_documents over collected config documents +
  server_agent_json + debug_agents_output). AB7-S3 ported
  debug heap-dump (endpoint/discover, directory resolve,
  POST /api/debug/heap-dump scripted http). AB7-S4 ported
  auth list (known+configured provider integrations, env
  connections via provider_env + auth_models output;
  credential store empty in scripted host, catalog display
  names modeled locally). AB7-S5 ported auth login
  non-interactive resolution (target/method/answer errors;
  key/oauth completion paths modeled as terminal-required
  in scripted host). AB7-S6 ported auth logout/switch
  non-interactive resolution (intro, integration resolve,
  no-stored-credentials in scripted host). Remaining
  context loading (lib/cli.ml 2294-13105)
  and command execution bodies remain unported.
- Host model: ClState scripted env/fs/clock/rand with real-fs
  mirroring under the case FIX root; NO_PROXY merge and
  Pty.unsetenv in Cli.run are unobservable and skipped. Run JSON
  report timestamps are normalized to 0 on both sides (tick
  counts diverge across the unmodeled context load). Debug-log
  files are name/content-normalized in the fs dump.
- Native-build notes: unit.sa is ~78MB (SA_MAX_SOURCE_BYTES
  raised to 200MB in the runner); `as` on the whole unit.s can
  OOM on htch-runtime under load — 25027 is the verified venue.
  fn-size warnings remain on cl_dispatch_with_precheck (4247),
  cl_completions_help_for (2392), cl_cmd_root (2189); all under
  the 5000 error limit.
