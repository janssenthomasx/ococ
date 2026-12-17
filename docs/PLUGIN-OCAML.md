# OCaml plugins (0.1.13: no Bun/Node)

Direction (user, 2026-12-17): 0.1.13 removes Bun completely;
the system must not need Bun or Node installed. Plugins are
therefore **compiled OCaml executables** speaking the same
NDJSON RPC of the original plugin API, so the original plugin
API surface (hooks, tools, commands, transforms, rpc,
artifact/vcs/worktree callbacks) is preserved. Tool calls are
written in OCaml.

## Layout

A plugin directory ships executables:

```
my-plugin/
  server    # server part (hooks/tools/commands/...)
  tui       # TUI part (commands/slots/toasts), optional
```

`index`/`plugin` executables are accepted as the server
entry. A standalone executable file in a `plugin/` or
`plugins/` discovery directory is a server plugin. Discovery
order, configured entries, remove operations and load-failure
isolation are unchanged from the original semantics.

## Writing one

Use `lib/plugin_sdk.ml` (+ `lib/json.ml`, both standalone):

```ocaml
open Plugin_sdk

let () =
  serve_server
    { (default_server ~id:"my.plugin") with
      hooks =
        [ { domain = "session"; name = "prompt"; provider_id = None;
            run =
              (fun event ->
                match Json.find "text" event with
                | Some (Json.String text) ->
                    Ok (Json.Object [ ("text", Json.String (text ^ " [plugin]")) ])
                | _ -> Ok event) } ];
      tools =
        [ { name = "echo"; description = "Echo input";
            input = Some (Json.Object [ ("type", Json.String "object") ]);
            run =
              (fun ~input ~context:_ ->
                Ok (Json.Object [ ("output", input) ])) } ] }
```

```bash
ocamlopt -thread -o server unix.cmxa threads.cmxa json.ml plugin_sdk.ml main.ml
chmod +x server
```

TUI plugins use `serve_tui` the same way and ship as `tui`.
See `examples/ocaml-plugin/`.

`default_server` fields beyond hooks/tools: `commands`,
`rpcs` (typed failures via `rpc_error`, events via
`emit_rpc_event`), `transforms` (a thunk evaluated after
`on_load`, so it can depend on the seeded registry state in
the load params; the snapshot is the full seeded state with
edits applied — `snapshot_of_seed state` gives the canonical
shape agent `{agents:[...],default}`, command
`[{name,description}]`, provider
`[{provider,models:[...]}]`, model
`{models:{providerID:[...]},defaultModel}`),
`artifact_providers` / `vcs_providers` / `worktree_providers`
(with `*_default`), `on_load` (setup;
may `call_host` reverse RPCs such as `storage.get/set`,
`session.list`, `artifact.reload`), `on_rpc`, `on_event`,
`on_dispose`. Artifact file bytes travel base64; the SDK
provides `base64_encode`/`base64_decode`.

## Protocol

Server: newline-delimited JSON on stdin/stdout. Requests
`{id, method, params}`, replies `{id, result|error}`.
Methods: `load` (reply registers id/hooks/tools/commands/
rpcs/transforms and optional artifact/vcs/worktree provider
metadata), `hook`, `tool`, `command_execute`,
`artifact_call`, `vcs_call`, `worktree_call`, `rpc_call`,
`emit_event`, `dispose`, `ping`. The plugin may issue
reverse requests `{reverse_id, method, params}` (storage,
domain lists, reloads) via `Plugin_sdk.call_host`.
Only tool `execute.before` hook errors reject the call;
other hook failures are swallowed, as in the original.

TUI: the plugin emits `{type:"ready", id, commands,
bindings, modes, toasts, slots, slotTexts, pages}`, then
answers `dispatch` / `slot_render` / `cleanup` lines
(dialog/panel lines are also part of the protocol; the SDK
covers the common surface).

Each OCaml plugin is its own process (RSS-bounded, crash
isolation); stderr is drained to a tail buffer, never mixed
into the protocol stream.

## JS/TS plugins

JS/TS entries (`.js/.mjs/.cjs/.ts/...`, package.json JS
entrypoints) fail with an explicit migration error naming
the entry and the OCaml layout above — never silently
skipped, and Bun/Node is never spawned. There is no legacy
JS runtime and no escape hatch; `.ml` sources fail with a
compile-first error.
