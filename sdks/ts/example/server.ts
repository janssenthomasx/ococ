#!/usr/bin/env bun
import { ServerPlugin, serveServer } from "../opencode_plugin.ts";

const plugin = new ServerPlugin("example.ts");

plugin.hook("session", "prompt", (event) =>
  typeof event.text === "string"
    ? { ...event, text: event.text + " [ts-plugin]" }
    : event,
);

plugin.tool(
  "echo",
  "Echo input",
  (input) => ({ output: input, content: "echo:" + (input?.text ?? "") }),
  { type: "object" },
);

await serveServer(plugin);
