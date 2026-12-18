# SA plugin SDK

SA is the eventual target runtime (sla → sa, OCaml → sa),
so the plugin SDK needs an SA edition with the same surface
as the other languages in `../` (protocol: `../README.md`).

Status: interface definition + example skeleton. The host
side needs nothing new — a plugin is an executable named
`server`/`tui` speaking NDJSON on stdin/stdout, so an
SA-compiled plugin binary drops in unchanged. What remains
is the SA-side library: a JSON value layer and line IO on
top of sa_std (bear's ocaml-sci), then this interface
implemented against it. Until that lands, write plugins in
sla or OCaml and compile to SA, or use another SDK here.

## Files

- `opencode_plugin.sai` — the SDK interface: JSON value
  handles, server/tui registration records, dispatch entry
  points, reverse RPC, helpers. Signatures follow the
  sa_std `.sai` convention (`@extern` declarations).
- `example/server.sa`, `example/tui.sa` — example plugins
  in SA syntax against that interface (session prompt hook
  + echo tool; hello TUI command), mirroring the other
  languages' examples.

## Build / ship (once the SA library lands)

```bash
# with the SA toolchain (ocaml-sci): compile the example
# plus the SDK implementation to a native executable
sa build example/server.sa -o my-plugin/server
sa build example/tui.sa -o my-plugin/tui
```

Ship `server`/`tui` in a plugin directory (e.g. under a
config dir's `plugin/`). Log to stderr only; stdout is the
protocol channel.
