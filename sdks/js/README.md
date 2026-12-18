# JavaScript plugin SDK (Bun / Node)

`opencode_plugin.js`, ESM, no dependencies. For users who
have Bun (Node also works). Protocol: see `../README.md`.

## Ship with Bun shebang (no build)

```bash
mkdir -p my-plugin
cp opencode_plugin.js example/server.js example/tui.js my-plugin/
cd my-plugin
# adjust the import path in server.js/tui.js to ./opencode_plugin.js
cp server.js server && cp tui.js tui
chmod +x server tui   # shebang: #!/usr/bin/env bun
```

## Or compile standalone binaries with Bun

```bash
bun build --compile example/server.js --outfile my-plugin/server
bun build --compile example/tui.js --outfile my-plugin/tui
```

Compiled binaries need no Bun/Node at runtime. Place
`my-plugin/` under a config dir's `plugin/`.

## API

`new ServerPlugin(id)` with `.hook(domain, name, run,
providerID?)`, `.tool(name, description, run, inputSchema?)`,
`.command(name, run, description?)`, `.rpc(id, methods)` +
`onRpc`, `.artifactProvider({...})`, `.vcsProvider({...})` /
`.worktreeProvider({...})`, `transforms` thunk,
`onLoad`/`onEvent`/`onDispose`; `await serveServer(plugin)`.
Handlers may be async. Reverse RPC: `callHost(method,
params)`; events: `emitRpcEvent(rpcID, name, data)`; helpers:
`snapshotOfSeed(state)`, `base64Encode/Decode`, `RpcError`.

`new TuiPlugin(id)` with `.command(key, run, {id, title,
description, slash})`, `toasts`, `slots`, `slotTexts`,
`onCleanup`; `await serveTui(plugin)`. Command `run(input)`
returns toast messages.

Log to stderr only; stdout is the protocol channel.
