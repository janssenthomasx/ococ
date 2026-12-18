#!/usr/bin/env bun
import { TuiPlugin, serveTui } from "../opencode_plugin.ts";

const plugin = new TuiPlugin("example.ts.tui");
plugin.toasts = ["hello from ts plugin"];
plugin.slots = ["append:sidebar.content"];
plugin.command("example.hello", (input) => ["ran:" + (input ?? "")], {
  id: "example.hello",
  title: "Hello",
  slash: "hello",
});

await serveTui(plugin);
