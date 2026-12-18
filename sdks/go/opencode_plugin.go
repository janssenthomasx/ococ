// Package opencode is the Go plugin SDK: a plugin is an
// executable named server and/or tui speaking NDJSON on
// stdin/stdout (see ../README.md). Stdlib only; copy this
// file into your module (package main works too: rename the
// package clause) or vendor it as a local package.
package opencode

import (
	"bufio"
	"encoding/base64"
	"encoding/json"
	"fmt"
	"os"
)

// JSON is the wire value type.
type JSON = any

type RpcError struct {
	Type    string
	Message string
	Data    JSON
}

func (e *RpcError) Error() string { return e.Message }

var (
	stdin  = bufio.NewReader(os.Stdin)
	stashed []map[string]JSON
	nextReverseID = 1
)

func emit(v JSON) {
	b, _ := json.Marshal(v)
	os.Stdout.Write(append(b, '\n'))
}

// EmitRpcEvent sends an unsolicited rpc event to subscribers.
func EmitRpcEvent(rpcID, name string, data JSON) {
	emit(map[string]JSON{
		"event": "rpc.event", "rpcID": rpcID, "name": name,
		"type": "rpc." + rpcID + "." + name, "data": data,
	})
}

func Base64Encode(data []byte) string {
	return base64.StdEncoding.EncodeToString(data)
}

func Base64Decode(text string) ([]byte, error) {
	return base64.StdEncoding.DecodeString(text)
}

func readMessage() (map[string]JSON, bool) {
	if len(stashed) > 0 {
		msg := stashed[0]
		stashed = stashed[1:]
		return msg, true
	}
	for {
		line, err := stdin.ReadBytes('\n')
		if len(line) == 0 && err != nil {
			return nil, false
		}
		var msg map[string]JSON
		if json.Unmarshal(line, &msg) == nil {
			return msg, true
		}
		if err != nil {
			return nil, false
		}
	}
}

// CallHost issues a reverse RPC into the host (storage.*,
// *.list, reloads...). Requests arriving while awaiting the
// reply are stashed and served after the current request.
func CallHost(method string, params JSON) (JSON, error) {
	id := nextReverseID
	nextReverseID++
	if params == nil {
		params = map[string]JSON{}
	}
	emit(map[string]JSON{"reverse_id": id, "method": method, "params": params})
	for {
		line, err := stdin.ReadBytes('\n')
		if len(line) == 0 && err != nil {
			return nil, fmt.Errorf("host closed")
		}
		var msg map[string]JSON
		if json.Unmarshal(line, &msg) != nil {
			continue
		}
		if rid, ok := msg["reverse_id"].(float64); ok && int(rid) == id {
			if message, ok := msg["error"].(string); ok {
				return nil, fmt.Errorf("%s", message)
			}
			return msg["result"], nil
		}
		stashed = append(stashed, msg)
	}
}

// SnapshotOfSeed builds the canonical transform snapshot for
// a seeded registry state (the state load param).
func SnapshotOfSeed(state JSON) JSON {
	values := func(v JSON) []JSON {
		switch t := v.(type) {
		case map[string]JSON:
			out := []JSON{}
			for _, value := range t {
				out = append(out, value)
			}
			return out
		case []JSON:
			return t
		}
		return []JSON{}
	}
	field := func(name string, v JSON) JSON {
		if m, ok := v.(map[string]JSON); ok {
			if value, ok := m[name]; ok {
				return value
			}
		}
		return map[string]JSON{}
	}
	agent := field("agent", state)
	model := field("model", state)
	snapAgent := map[string]JSON{"agents": values(field("agents", agent))}
	if m, ok := agent.(map[string]JSON); ok {
		if d, ok := m["default"]; ok {
			snapAgent["default"] = d
		}
	}
	commands := []JSON{}
	for _, cmd := range values(field("command", state)) {
		entry := map[string]JSON{"name": field("name", cmd)}
		if m, ok := cmd.(map[string]JSON); ok {
			if d, ok := m["description"]; ok {
				entry["description"] = d
			}
		}
		commands = append(commands, entry)
	}
	providers := []JSON{}
	for _, rec := range values(field("provider", state)) {
		entry := map[string]JSON{
			"provider": field("provider", rec),
			"models":   values(field("models", rec)),
		}
		if m, ok := rec.(map[string]JSON); ok {
			if c, ok := m["sourceConnection"]; ok {
				entry["sourceConnection"] = c
			}
		}
		providers = append(providers, entry)
	}
	models := map[string]JSON{}
	if m, ok := field("models", model).(map[string]JSON); ok {
		for pid, ms := range m {
			models[pid] = values(ms)
		}
	}
	snapModel := map[string]JSON{"models": models}
	if m, ok := model.(map[string]JSON); ok {
		if d, ok := m["defaultModel"]; ok {
			snapModel["defaultModel"] = d
		}
	}
	return map[string]JSON{
		"agent": snapAgent, "command": commands,
		"provider": providers, "model": snapModel,
	}
}

type Hook struct {
	Domain     string
	Name       string
	ProviderID string // "" matches any
	Run        func(event JSON) (JSON, error)
}

type Tool struct {
	Name        string
	Description string
	Input       JSON // JSON schema, may be nil
	Run         func(input, context JSON) (JSON, error)
}

type Command struct {
	Name        string
	Description string
	Run         func(invocation JSON) error
}

type ArtifactProvider struct {
	ID              string
	Name            string
	Capabilities    []string
	Audiences       []string
	DefaultAudience string
	Prompt          string
	HasRead         bool
	Run             func(op string, input JSON) (JSON, error)
}

type CallbackProvider struct {
	ID      string
	Name    string
	HasInit bool
	HasBase bool
	Run     func(op string, input JSON, abortAfterMs *int) (JSON, error)
}

type ServerPlugin struct {
	ID                 string
	Hooks              []Hook
	Tools              []Tool
	Commands           []Command
	Rpcs               map[string][]string // rpc id -> methods
	Transforms         func() JSON
	ArtifactProviders  []ArtifactProvider
	ArtifactDefault    string
	VcsProviders       []CallbackProvider
	VcsDefault         string
	WorktreeProviders  []CallbackProvider
	WorktreeDefault    string
	OnLoad             func(params JSON) error
	OnRpc              func(rpcID, method string, input JSON) (JSON, *RpcError)
	OnEvent            func(event JSON)
	OnDispose          func()
}

func (p *ServerPlugin) loadResult() JSON {
	hooks := []JSON{}
	for _, h := range p.Hooks {
		entry := map[string]JSON{"domain": h.Domain, "name": h.Name}
		if h.ProviderID != "" {
			entry["providerID"] = h.ProviderID
		}
		hooks = append(hooks, entry)
	}
	tools := []JSON{}
	for _, t := range p.Tools {
		entry := map[string]JSON{"name": t.Name, "description": t.Description}
		if t.Input != nil {
			entry["input"] = t.Input
		}
		tools = append(tools, entry)
	}
	commands := []JSON{}
	for _, c := range p.Commands {
		entry := map[string]JSON{"name": c.Name}
		if c.Description != "" {
			entry["description"] = c.Description
		}
		commands = append(commands, entry)
	}
	rpcs := []JSON{}
	for id := range p.Rpcs {
		rpcs = append(rpcs, id)
	}
	transforms := JSON(map[string]JSON{})
	if p.Transforms != nil {
		transforms = p.Transforms()
	}
	artifacts := []JSON{}
	for _, a := range p.ArtifactProviders {
		artifacts = append(artifacts, map[string]JSON{
			"id": a.ID, "name": a.Name,
			"capabilities": orEmpty(a.Capabilities),
			"audiences":    orEmpty(a.Audiences),
			"defaultAudience": a.DefaultAudience,
			"prompt": a.Prompt, "hasRead": a.HasRead,
		})
	}
	callbacks := func(table []CallbackProvider) []JSON {
		out := []JSON{}
		for _, c := range table {
			entry := map[string]JSON{
				"id": c.ID, "hasInit": c.HasInit, "hasBase": c.HasBase,
			}
			if c.Name != "" {
				entry["name"] = c.Name
			}
			out = append(out, entry)
		}
		return out
	}
	result := map[string]JSON{
		"id": p.ID, "hooks": hooks, "tools": tools,
		"commands": commands, "rpcs": rpcs, "transforms": transforms,
		"artifactProviders": artifacts,
		"vcsProviders":      callbacks(p.VcsProviders),
		"worktreeProviders": callbacks(p.WorktreeProviders),
	}
	if p.ArtifactDefault != "" {
		result["artifactDefault"] = p.ArtifactDefault
	}
	if p.VcsDefault != "" {
		result["vcsDefault"] = p.VcsDefault
	}
	if p.WorktreeDefault != "" {
		result["worktreeDefault"] = p.WorktreeDefault
	}
	return result
}

func orEmpty(values []string) []string {
	if values == nil {
		return []string{}
	}
	return values
}

func strField(m map[string]JSON, name string) string {
	if s, ok := m[name].(string); ok {
		return s
	}
	return ""
}

// ServeServer runs the server plugin loop until stdin closes.
func ServeServer(p *ServerPlugin) {
	disposed := false
	reply := func(id, result JSON) {
		emit(map[string]JSON{"id": id, "result": result})
	}
	replyError := func(id JSON, message string) {
		emit(map[string]JSON{"id": id, "error": message})
	}
	for {
		msg, ok := readMessage()
		if !ok {
			return
		}
		func() {
			defer func() {
				if r := recover(); r != nil {
					replyError(msg["id"], fmt.Sprint(r))
				}
			}()
			id := msg["id"]
			params, _ := msg["params"].(map[string]JSON)
			if params == nil {
				params = map[string]JSON{}
			}
			switch strField(msg, "method") {
			case "load":
				if p.OnLoad != nil {
					if err := p.OnLoad(params); err != nil {
						replyError(id, err.Error())
						return
					}
				}
				reply(id, p.loadResult())
			case "ping":
				reply(id, nil)
			case "hook":
				event := params["event"]
				if event == nil {
					event = map[string]JSON{}
				}
				for _, h := range p.Hooks {
					if h.Domain == strField(params, "domain") &&
						h.Name == strField(params, "name") &&
						(h.ProviderID == "" ||
							h.ProviderID == strField(params, "providerID")) {
						mutated, err := h.Run(event)
						if err != nil {
							replyError(id, err.Error())
							return
						}
						event = mutated
					}
				}
				reply(id, event)
			case "tool":
				for _, t := range p.Tools {
					if t.Name == strField(params, "name") {
						context := params["context"]
						if context == nil {
							context = map[string]JSON{}
						}
						result, err := t.Run(params["input"], context)
						if err != nil {
							replyError(id, err.Error())
						} else {
							reply(id, result)
						}
						return
					}
				}
				replyError(id, "Plugin tool not found: "+strField(params, "name"))
			case "command_execute":
				for _, c := range p.Commands {
					if c.Name == strField(params, "name") {
						invocation := params["invocation"]
						if invocation == nil {
							invocation = map[string]JSON{}
						}
						if err := c.Run(invocation); err != nil {
							replyError(id, err.Error())
						} else {
							reply(id, nil)
						}
						return
					}
				}
				replyError(id, "Command not found: "+strField(params, "name"))
			case "artifact_call":
				for _, a := range p.ArtifactProviders {
					if a.ID == strField(params, "providerID") {
						result, err := a.Run(strField(params, "op"), params["input"])
						if err != nil {
							replyError(id, err.Error())
						} else {
							reply(id, result)
						}
						return
					}
				}
				replyError(id, "Artifact provider not found: "+strField(params, "providerID"))
			case "vcs_call", "worktree_call":
				table := p.VcsProviders
				if strField(msg, "method") == "worktree_call" {
					table = p.WorktreeProviders
				}
				for _, c := range table {
					if c.ID == strField(params, "providerID") {
						var abort *int
						if ms, ok := params["abortAfterMs"].(float64); ok {
							v := int(ms)
							abort = &v
						}
						result, err := c.Run(strField(params, "op"), params["input"], abort)
						if err != nil {
							replyError(id, err.Error())
						} else {
							reply(id, result)
						}
						return
					}
				}
				replyError(id, "Provider not found: "+strField(params, "providerID"))
			case "rpc_call":
				rpcID := strField(params, "rpcID")
				name := strField(params, "method")
				failure := func(e *RpcError) {
					body := map[string]JSON{"type": e.Type, "message": e.Message}
					if e.Data != nil {
						body["data"] = e.Data
					}
					reply(id, map[string]JSON{"ok": false, "failure": body})
				}
				methods, known := p.Rpcs[rpcID]
				switch {
				case disposed || !known:
					failure(&RpcError{Type: "rpc.unavailable",
						Message: "RPC is unavailable: " + rpcID})
				case !contains(methods, name):
					failure(&RpcError{Type: "rpc.method_not_found",
						Message: "Unknown RPC method: " + rpcID + "." + name})
				default:
					result, rpcErr := func() (result JSON, rpcErr *RpcError) {
						defer func() {
							if recover() != nil {
								rpcErr = &RpcError{Type: "rpc.internal",
									Message: "RPC call failed"}
							}
						}()
						if p.OnRpc == nil {
							return nil, &RpcError{Type: "rpc.internal",
								Message: "RPC call failed"}
						}
						return p.OnRpc(rpcID, name, params["input"])
					}()
					if rpcErr != nil {
						failure(rpcErr)
					} else {
						reply(id, map[string]JSON{"ok": true, "result": result})
					}
				}
			case "emit_event":
				if event, ok := params["event"]; ok && p.OnEvent != nil {
					p.OnEvent(event)
				}
				reply(id, nil)
			case "dispose":
				disposed = true
				if p.OnDispose != nil {
					p.OnDispose()
				}
				reply(id, nil)
			case "":
				// no method: ignore, as the OCaml SDK does
			default:
				replyError(id, "Unknown plugin method: "+strField(msg, "method"))
			}
		}()
	}
}

func contains(values []string, want string) bool {
	for _, v := range values {
		if v == want {
			return true
		}
	}
	return false
}

// ---------- TUI plugin ----------

type TuiCommand struct {
	Key         string
	ID          string
	Title       string
	Description string
	Slash       string
	Run         func(input *string) ([]string, error) // toast messages
}

type SlotText struct {
	Placement string
	Path      string
	Text      string
}

type TuiPlugin struct {
	ID         string
	Commands   []TuiCommand
	Toasts     []string
	Slots      []string
	SlotTexts  []SlotText
	OnCleanup  func()
}

// ServeTui runs the TUI plugin loop until cleanup/EOF.
func ServeTui(p *TuiPlugin) {
	slotTexts := []JSON{}
	for _, s := range p.SlotTexts {
		slotTexts = append(slotTexts, map[string]JSON{
			"placement": s.Placement, "path": s.Path, "text": s.Text,
		})
	}
	commands := []JSON{}
	for _, c := range p.Commands {
		entry := map[string]JSON{
			"key": c.Key, "id": nullable(c.ID),
			"title": nullable(c.Title), "description": nullable(c.Description),
		}
		if c.Slash != "" {
			entry["slash"] = c.Slash
		}
		commands = append(commands, entry)
	}
	toasts := []JSON{}
	for _, m := range p.Toasts {
		toasts = append(toasts, map[string]JSON{"message": m})
	}
	emit(map[string]JSON{
		"type": "ready", "id": p.ID, "commands": commands,
		"bindings": []JSON{}, "modes": []JSON{}, "toasts": toasts,
		"slots": orEmpty(p.Slots), "slotTexts": slotTexts, "pages": []JSON{},
	})
	for {
		msg, ok := readMessage()
		if !ok {
			return
		}
		switch strField(msg, "type") {
		case "dispatch":
			cid := strField(msg, "id")
			var input *string
			if s, ok := msg["input"].(string); ok {
				input = &s
			}
			found := false
			for _, c := range p.Commands {
				if cid == c.Key || cid == c.ID || cid == c.Slash {
					found = true
					messages, err := c.Run(input)
					if err != nil {
						emit(map[string]JSON{
							"type": "dispatch_result", "error": err.Error(),
							"toasts": []JSON{}, "slotTexts": slotTexts,
						})
					} else {
						out := []JSON{}
						for _, m := range messages {
							out = append(out, map[string]JSON{"message": m})
						}
						emit(map[string]JSON{
							"type": "dispatch_result", "toasts": out,
							"slotTexts": slotTexts,
						})
					}
					break
				}
			}
			if !found {
				emit(map[string]JSON{
					"type": "dispatch_result",
					"error": "Unknown command: " + cid,
					"toasts": []JSON{}, "slotTexts": slotTexts,
				})
			}
		case "slot_render":
			emit(map[string]JSON{
				"type": "slot_render_result", "slotTexts": slotTexts,
			})
		case "cleanup":
			if p.OnCleanup != nil {
				p.OnCleanup()
			}
			emit(map[string]JSON{"type": "cleanup_result"})
			return
		}
	}
}

func nullable(s string) JSON {
	if s == "" {
		return nil
	}
	return s
}
