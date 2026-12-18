//go:build ignore

package main

import opencode "example.com/myplugin/opencode"

func main() {
	opencode.ServeServer(&opencode.ServerPlugin{
		ID: "example.go",
		Hooks: []opencode.Hook{{
			Domain: "session", Name: "prompt",
			Run: func(event opencode.JSON) (opencode.JSON, error) {
				if m, ok := event.(map[string]opencode.JSON); ok {
					if text, ok := m["text"].(string); ok {
						m["text"] = text + " [go-plugin]"
					}
					return m, nil
				}
				return event, nil
			},
		}},
		Tools: []opencode.Tool{{
			Name: "echo", Description: "Echo input",
			Input: map[string]opencode.JSON{"type": "object"},
			Run: func(input, context opencode.JSON) (opencode.JSON, error) {
				text := ""
				if m, ok := input.(map[string]opencode.JSON); ok {
					text, _ = m["text"].(string)
				}
				return map[string]opencode.JSON{
					"output": input, "content": "echo:" + text,
				}, nil
			},
		}},
	})
}
