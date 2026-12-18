#!/usr/bin/env python3
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))
from opencode_plugin import ServerPlugin, serve_server

plugin = ServerPlugin(id="example.python")


@plugin.hook("session", "prompt")
def prompt(event):
    if isinstance(event.get("text"), str):
        return {**event, "text": event["text"] + " [python-plugin]"}
    return event


@plugin.tool("echo", "Echo input", input_schema={"type": "object"})
def echo(input, context):
    text = input.get("text", "") if isinstance(input, dict) else ""
    return {"output": input, "content": "echo:" + text}


if __name__ == "__main__":
    serve_server(plugin)
