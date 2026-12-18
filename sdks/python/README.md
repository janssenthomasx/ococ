# Python plugin SDK

`opencode_plugin.py` is a single-file, stdlib-only SDK.
Protocol: see `../README.md`.

## Build / ship

No build step. Ship the SDK next to your entry scripts and
make thin executable wrappers named `server` / `tui`:

```bash
mkdir -p my-plugin
cp opencode_plugin.py example/server.py example/tui.py my-plugin/
cd my-plugin
printf '#!/bin/sh\nexec python3 "$(dirname "$0")/server.py"\n' > server
printf '#!/bin/sh\nexec python3 "$(dirname "$0")/tui.py"\n' > tui
chmod +x server tui
```

(Or copy `example/server.py` to `server` directly with the
SDK import path adjusted; it already has a shebang.)

Place `my-plugin/` under a config dir's `plugin/`. Requires
`python3` on the host at runtime.

## API

`ServerPlugin(id)` with `.hook(domain, name, run,
provider_id=None)`, `.tool(name, description, run,
input_schema=None)`, `.command(name, run, description=None)`,
`.rpc(id, methods)` + `on_rpc`, `.artifact_provider(...)`,
`.vcs_provider(...)` / `.worktree_provider(...)`,
`transforms` thunk, `on_load` / `on_event` / `on_dispose`
callbacks; `serve_server(plugin)`. Reverse RPC:
`call_host(method, params)`; unsolicited events:
`emit_rpc_event(rpc_id, name, data)`; helpers:
`snapshot_of_seed(state)`, `base64_encode/decode`,
`RpcError(type, message, data=None)`.

`TuiPlugin(id)` with `.command(key, run, id=, title=,
description=, slash=)`, `toasts`, `slots`, `slot_texts`,
`on_cleanup`; `serve_tui(plugin)`. Command `run(input)`
returns a list of toast messages.

Log to stderr only; stdout is the protocol channel.
