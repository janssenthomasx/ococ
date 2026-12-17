# OCaml plugin example

```bash
cp ../../lib/json.ml ../../lib/plugin_sdk.ml .
ocamlopt -thread -o server unix.cmxa threads.cmxa json.ml plugin_sdk.ml server.ml
ocamlopt -thread -o tui unix.cmxa threads.cmxa json.ml plugin_sdk.ml tui.ml
```

Ship the resulting `server`/`tui` executables in a plugin
directory (e.g. under a config dir's `plugin/`). Protocol and
migration notes: `docs/PLUGIN-OCAML.md`.
