# Go plugin SDK

`opencode_plugin.go` (package `opencode`, stdlib only).
Protocol: see `../README.md`.

## Build / ship

```bash
mkdir -p my-plugin/opencode
cp opencode_plugin.go my-plugin/opencode/
cp example/server.go example/tui.go my-plugin/
cd my-plugin
# remove the //go:build ignore lines from server.go/tui.go,
# they only keep this repo's example out of ./... builds
go mod init example.com/myplugin
mkdir -p cmd/server cmd/tui
mv server.go cmd/server/main.go
mv tui.go cmd/tui/main.go
go build -o server ./cmd/server
go build -o tui ./cmd/tui
```

Ship `server`/`tui` in a plugin directory (e.g. under a
config dir's `plugin/`). Static binary, no runtime deps.

## API

`ServeServer(&ServerPlugin{ID, Hooks, Tools, Commands, Rpcs,
Transforms, ArtifactProviders, VcsProviders,
WorktreeProviders, OnLoad, OnRpc, OnEvent, OnDispose})`,
`ServeTui(&TuiPlugin{ID, Commands, Toasts, Slots, SlotTexts,
OnCleanup})`. Wire values are `JSON` (= `any`, decoded as
`map[string]JSON` / `[]JSON` / `string` / `float64` / `bool`
/ `nil`). Helpers: `CallHost`, `EmitRpcEvent`,
`SnapshotOfSeed`, `Base64Encode/Decode`, `RpcError`.

Log to stderr only; stdout is the protocol channel.
