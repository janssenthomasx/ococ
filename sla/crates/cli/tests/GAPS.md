# cli gaps

- Levenshtein, strip_dashes, version/channel constants are real SLA.
- Help texts modeled by length + first line in harness; full help
  rendering, flag parsing, context loading (config/catalog/agents/
  plugins/store/discovery), serve/TUI/mini/run execution, auth,
  models, session, acp, stats, service, mcp, plugin, debug,
  upgrade/uninstall/api/reload/machine/pair commands and all host
  wiring are modeled in the oracle stubs, not ported.
- Oracle stubs model the full dependency surface (Plugin, Auth_login,
  Models_catalog, Credential, Service, Stats_debug, Global_paths,
  Store_wiring, Tool_hooks, Session_store, Turn, Mini_live, Acp,
  Permission, Agent, Tool_loop, Run_cmd, Mcp/Mcp_wiring/Mcp_remote,
  Tui_*, Server_*, Machine, Completions, Notty_unix, Debug_log...);
  real lib files compiled: service, tool_grep, tui_screens,
  tui_message, stats_debug, config_watch, machine, completions, cli.
- Harness rows root-help/run-help/suggest/suggest-none/unknown/
  unexpected are modeled expected values matching the oracle.
