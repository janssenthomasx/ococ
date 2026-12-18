# TypeScript plugin SDK (Bun)

`opencode_plugin.ts`, no dependencies, typed surface
(`Json`, `HookRun`, `ToolRun`, `ServerPlugin`, `TuiPlugin`).
Bun runs TypeScript directly. Protocol: see `../README.md`.

## Ship with Bun shebang (no build)

```bash
mkdir -p my-plugin
cp opencode_plugin.ts example/server.ts example/tui.ts my-plugin/
cd my-plugin
# adjust the import path in server.ts/tui.ts to ./opencode_plugin.ts
cp server.ts server && cp tui.ts tui
chmod +x server tui   # shebang: #!/usr/bin/env bun
```

## Or compile standalone binaries with Bun

```bash
bun build --compile example/server.ts --outfile my-plugin/server
bun build --compile example/tui.ts --outfile my-plugin/tui
```

Compiled binaries need no Bun/Node at runtime. Place
`my-plugin/` under a config dir's `plugin/`.

## API

Same as the JavaScript SDK (`../js/README.md`), with types.
Handlers may be async. Log to stderr only; stdout is the
protocol channel.
