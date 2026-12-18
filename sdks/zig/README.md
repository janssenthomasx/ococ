# Zig plugin SDK

`opencode_plugin.zig`, single file, std only (wire values
are `std.json.Value`). Protocol: see `../README.md`.

## Build / ship

```bash
zig build-exe -O ReleaseSafe -femit-bin=my-plugin/server example/server.zig
zig build-exe -O ReleaseSafe -femit-bin=my-plugin/tui example/tui.zig
```

Ship `server`/`tui` in a plugin directory (e.g. under a
config dir's `plugin/`).

## API

`oc.serveServer(.{ .id, .hooks, .tools, .commands, .rpcs,
.transforms, .artifact_providers, .vcs_providers,
.worktree_providers, .on_load, .on_rpc, .on_event,
.on_dispose })`, `oc.serveTui(.{...})`. Callbacks receive a
per-message arena allocator; return the reply `Json`, or an
error with `oc.last_error` set (rpc: `oc.last_rpc_error`).
Helpers: `oc.obj/put/get/getString`, `oc.callHost`,
`oc.emitRpcEvent`, `oc.snapshotOfSeed`,
`oc.base64Encode/Decode`.

Log to stderr only; stdout is the protocol channel.
