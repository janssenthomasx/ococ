#!/usr/bin/env bun
import { ServerPlugin, serveServer } from "../opencode_plugin.js";

const plugin = new ServerPlugin("example.js");

plugin.hook("session", "prompt", (event) =>
  typeof event.text === "string"
    ? { ...event, text: event.text + " [js-plugin]" }
    : event,
);

plugin.tool(
  "echo",
  "Echo input",
  (input) => ({ output: input, content: "echo:" + (input?.text ?? "") }),
  { type: "object" },
);

await serveServer(plugin);
