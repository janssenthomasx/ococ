# opencode plugin SDKs

A plugin is a directory shipping executables named `server`
and/or `tui` (`index`/`plugin` are accepted as the server
entry; a standalone executable in a `plugin/`/`plugins/`
discovery directory is a server plugin). The host is
language-agnostic: any binary speaking the NDJSON protocol
below on stdin/stdout is a plugin. These SDKs wrap that
protocol per language; the OCaml SDK is `lib/plugin_sdk.ml`
(see `docs/PLUGIN-OCAML.md`).

| Language | SDK | Example |
|---|---|---|
| OCaml | `ocaml/plugin_sdk.ml` + `ocaml/json.ml` (copy of `lib/`) | `ocaml/example/` |
| Python | `python/opencode_plugin.py` | `python/example/` |
| C | `c/opencode_plugin.h` (single header) | `c/example/` |
| C++ | `cpp/opencode_plugin.hpp` (single header) | `cpp/example/` |
| Rust | `rust/opencode_plugin.rs` (no crates) | `rust/example/` |
| Zig | `zig/opencode_plugin.zig` | `zig/example/` |
| Go | `go/opencode_plugin.go` | `go/example/` |
| SA | `sa/` (interface + skeleton; sla/OCaml compile to SA) | `sa/example/` |
| JavaScript | `js/opencode_plugin.js` (Bun/Node) | `js/example/` |
| TypeScript | `ts/opencode_plugin.ts` (Bun) | `ts/example/` |

## Server protocol (NDJSON, one JSON object per line)

Host → plugin requests: `{"id": <any>, "method": ..., "params": {...}}`
Plugin replies: `{"id": <same>, "result": ...}` or
`{"id": <same>, "error": "<message>"}`.

Methods:

- `load` — params `{path, options, location, state}`. Reply is
  the registration object:
  `{id, hooks:[{domain,name,providerID?}],
    tools:[{name,description,input?}],
    commands:[{name,description?}], rpcs:[<rpc id>...],
    transforms:{...},
    artifactProviders:[{id,name,capabilities,audiences,
      defaultAudience,prompt,hasRead}],
    vcsProviders:[{id,hasInit,hasBase,name?}],
    worktreeProviders:[...],
    artifactDefault?, vcsDefault?, worktreeDefault?}`
- `ping` — reply `null`.
- `hook` — params `{domain, name, providerID?, event}`; reply
  the (possibly mutated) event. Matching hooks run in order.
  An error reply rejects only `tool execute.before`; other
  hook failures are swallowed by the host.
- `tool` — params `{name, input, context}`; reply the tool
  result object (e.g. `{output, content}`).
- `command_execute` — params `{name, invocation}`; reply `null`.
- `artifact_call` — params `{providerID, op, input}`; op is
  destination/create/update/read/delete. File bytes travel
  base64 (`assets.<path>.bytesBase64`, read replies
  `{files:{path:base64}}`).
- `vcs_call` / `worktree_call` — params
  `{providerID, op, input, abortAfterMs?}`.
- `rpc_call` — params `{rpcID, method, input}`; reply
  `{ok:true, result}` or `{ok:false, failure:{type, message,
  data?}}`. Reserved failure types: `rpc.unavailable`,
  `rpc.method_not_found`, `rpc.invalid_input`,
  `rpc.invalid_output`, `rpc.internal`.
- `emit_event` — params `{event}`; reply `null`.
- `dispose` — reply `null`; further rpc calls are unavailable.
- Unknown method — error reply `Unknown plugin method: <m>`.

Plugin → host:

- Reverse request: `{"reverse_id": <int>, "method": ...,
  "params": ...}`; host replies `{"reverse_id": <same>,
  "result": ...}` or `{"reverse_id": <same>, "error": "..."}`.
  Requests arriving while awaiting a reply are stashed and
  served after the current request completes (SDKs do this).
- Unsolicited rpc event: `{"event":"rpc.event", "rpcID":...,
  "name":..., "type":"rpc.<rpcID>.<name>", "data":...}`.

Transforms: the `transforms` value in the load reply is the
full seeded registry snapshot with the plugin's edits applied
(agent/command/skill/provider/model domains), not a delta. SDKs
provide `snapshot_of_seed(state)` to build it from the `state`
load param.

## TUI protocol

On start the plugin emits one line:
`{"type":"ready", id, commands:[{key,id,title,description,
slash?}], bindings:[], modes:[], toasts:[{message}],
slots:[...], slotTexts:[{placement,path,text}], pages:[]}`

Host → plugin: `{"type":"dispatch", id, input?}`,
`{"type":"slot_render"}`, `{"type":"cleanup"}`.
Plugin replies `dispatch_result` (`{toasts:[{message}],
slotTexts, error?}`), `slot_render_result` (`{slotTexts}`),
`cleanup_result`.

## Notes

- stdout is the protocol channel: log to stderr only.
- Flush after every line.
- Ship the built executable as `server` and/or `tui` in the
  plugin directory, executable bit set.
