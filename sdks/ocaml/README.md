# OCaml plugin SDK

`plugin_sdk.ml` + `json.ml`, standalone (no opam packages).
This is a copy of `lib/plugin_sdk.ml` / `lib/json.ml` in the
main tree; keep the two in sync when either changes.
Protocol: see `../README.md`; background:
`docs/PLUGIN-OCAML.md`.

## Build / ship

```bash
cp json.ml plugin_sdk.ml example/server.ml example/tui.ml my-plugin/
cd my-plugin
ocamlopt -thread -o server unix.cmxa threads.cmxa json.ml plugin_sdk.ml server.ml
ocamlopt -thread -o tui unix.cmxa threads.cmxa json.ml plugin_sdk.ml tui.ml
```

Ship the resulting `server`/`tui` executables in a plugin
directory (e.g. under a config dir's `plugin/`).

## API

`serve_server { (default_server ~id) with hooks; tools;
commands; rpcs; transforms; artifact_providers;
vcs_providers; worktree_providers; on_load; on_rpc;
on_event; on_dispose }`, `serve_tui { id; commands; toasts;
slots; slot_texts; on_cleanup }`. Helpers: `call_host`,
`emit_rpc_event`, `snapshot_of_seed`, `base64_encode/decode`,
`rpc_error`. See `example/` and the header comment in
`plugin_sdk.ml`.
