//go:build ignore

package main

import opencode "example.com/myplugin/opencode"

func main() {
	opencode.ServeTui(&opencode.TuiPlugin{
		ID:     "example.go.tui",
		Toasts: []string{"hello from go plugin"},
		Slots:  []string{"append:sidebar.content"},
		Commands: []opencode.TuiCommand{{
			Key: "example.hello", ID: "example.hello",
			Title: "Hello", Slash: "hello",
			Run: func(input *string) ([]string, error) {
				text := ""
				if input != nil {
					text = *input
				}
				return []string{"ran:" + text}, nil
			},
		}},
	})
}
