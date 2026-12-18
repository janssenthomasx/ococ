# Zig plugin SDK

`opencode_plugin.zig`, single file, std only (wire values
are `std.json.Value`). Protocol: see `../README.md`.

Requires **Zig 0.17.0** (the SDK uses the 0.17 `std.Io`
API and unmanaged `std.json.ObjectMap`; earlier Zig
versions are not supported).

## Build / ship

Run from this directory:

```bash
mkdir -p my-plugin
zig build-exe -O ReleaseSafe --dep opencode_plugin -Mroot=example/server.zig -Mopencode_plugin=opencode_plugin.zig -femit-bin=my-plugin/server
zig build-exe -O ReleaseSafe --dep opencode_plugin -Mroot=example/tui.zig -Mopencode_plugin=opencode_plugin.zig -femit-bin=my-plugin/tui
```

The examples import the SDK as the named module
`opencode_plugin` (`@import("opencode_plugin")`); the
`--dep`/`-M` flags above map that name to
`opencode_plugin.zig`. Use the same flags for your own
`server.zig`/`tui.zig` (adjust the `-Mroot=` path).

Ship `server`/`tui` in a plugin directory (e.g. under a
config dir's `plugin/`).

## API

`oc.serveServer(init.io, .{ .id, .hooks, .tools, .commands,
.rpcs, .transforms, .artifact_providers, .vcs_providers,
.worktree_providers, .on_load, .on_rpc, .on_event,
.on_dispose })`, `oc.serveTui(init.io, .{...})`, where
`init` is the `std.process.Init` passed to `main`.
Callbacks receive a per-message arena allocator; return
the reply `Json`, or an error with `oc.last_error` set
(rpc: `oc.last_rpc_error`). Helpers: `oc.obj()` (empty
object), `oc.put(alloc, &value, key, field)`,
`oc.get/getString`, `oc.callHost`,
`oc.emitRpcEvent`, `oc.snapshotOfSeed`,
`oc.base64Encode/Decode`.

Log to stderr only; stdout is the protocol channel.
