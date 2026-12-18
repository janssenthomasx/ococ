# C plugin SDK

`opencode_plugin.h`, single header, C11, no dependencies
(includes a minimal JSON value type: parse/stringify/get/set).
Protocol: see `../README.md`.

## Build / ship

```bash
cc -O2 -std=c11 -Wall -o my-plugin/server example/server.c
cc -O2 -std=c11 -Wall -o my-plugin/tui example/tui.c
```

Define `OC_PLUGIN_IMPLEMENTATION` in exactly one translation
unit before including the header. Ship `server`/`tui` in a
plugin directory (e.g. under a config dir's `plugin/`).

## API

Fill `oc_server_plugin` (hooks/tools/commands/rpcs/
transforms/artifact+vcs+worktree providers/on_load/on_rpc/
on_event/on_dispose) and call `oc_serve_server(&plugin)`;
fill `oc_tui_plugin` and call `oc_serve_tui(&plugin)`.
Callbacks receive borrowed `oc_json*` and return a newly
allocated `oc_json*`, or NULL with `*error` set to a
malloc'd string (SDK frees it). Helpers: `oc_call_host`,
`oc_emit_rpc_event`, `oc_snapshot_of_seed`,
`oc_base64_encode/decode`, `oc_json_*` value API.

Log to stderr only; stdout is the protocol channel.
