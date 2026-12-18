#!/usr/bin/env bun
import { TuiPlugin, serveTui } from "../opencode_plugin.js";

const plugin = new TuiPlugin("example.js.tui");
plugin.toasts = ["hello from js plugin"];
plugin.slots = ["append:sidebar.content"];
plugin.command("example.hello", (input) => ["ran:" + (input ?? "")], {
  id: "example.hello",
  title: "Hello",
  slash: "hello",
});

await serveTui(plugin);
