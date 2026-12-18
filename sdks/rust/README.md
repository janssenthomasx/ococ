# Rust plugin SDK

`opencode_plugin.rs`, single file, no crates (includes a
minimal `Json` value type). Protocol: see `../README.md`.

## Build / ship

```bash
rustc -O -o my-plugin/server example/server.rs
rustc -O -o my-plugin/tui example/tui.rs
# or in a cargo project: copy opencode_plugin.rs into src/
# and add `mod opencode_plugin;`
```

Ship `server`/`tui` in a plugin directory (e.g. under a
config dir's `plugin/`).

## API

`ServerPlugin::new(id)` with `hooks`/`tools`/`commands`/
`rpcs`/`transforms`/artifact+vcs+worktree providers/
`on_load`/`on_rpc`/`on_event`/`on_dispose` fields (boxed
`FnMut`s returning `Result<_, String>`, `RpcError` for rpc);
`serve_server(&mut plugin)`. `TuiPlugin::new(id)` +
`serve_tui(&mut plugin)`. Helpers: `call_host`,
`emit_rpc_event`, `snapshot_of_seed`, `base64_encode/decode`,
`Json::parse/stringify/get/set`.

Log to stderr only; stdout is the protocol channel.
