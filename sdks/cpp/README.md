# C++ plugin SDK

`opencode_plugin.hpp`, single header, C++17, no dependencies
(wraps `../c/opencode_plugin.h`; copy both headers keeping
the relative layout or adjust the include). Protocol: see
`../README.md`.

## Build / ship

```bash
c++ -O2 -std=c++17 -Wall -o my-plugin/server example/server.cpp
c++ -O2 -std=c++17 -Wall -o my-plugin/tui example/tui.cpp
```

Ship `server`/`tui` in a plugin directory (e.g. under a
config dir's `plugin/`).

## API

`opencode::ServerPlugin` (hooks/tools/commands/rpcs/
transforms/artifact+vcs+worktree providers/on_load/on_rpc/
on_event/on_dispose as `std::function`s) +
`opencode::serve_server(plugin)`; `opencode::TuiPlugin` +
`serve_tui(plugin)`. `opencode::Json` is an RAII JSON value
(`get`/`at` borrow, `clone`/`set`/`push` own). Throw
`std::runtime_error` for handler errors, `opencode::RpcError`
for typed rpc failures. Helpers: `call_host`,
`emit_rpc_event`, `snapshot_of_seed`, `base64_encode/decode`.

Note: one plugin per process; up to 64 callbacks per kind
(trampoline table). Log to stderr only.
