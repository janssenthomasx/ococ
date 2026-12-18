#!/usr/bin/env python3
import os
import sys

sys.path.insert(0, os.path.join(os.path.dirname(__file__), ".."))
from opencode_plugin import TuiPlugin, serve_tui

plugin = TuiPlugin(id="example.python.tui")
plugin.toasts = ["hello from python plugin"]
plugin.slots = ["append:sidebar.content"]


@plugin.command("example.hello", id="example.hello", title="Hello",
                slash="hello")
def hello(input):
    return ["ran:" + (input or "")]


if __name__ == "__main__":
    serve_tui(plugin)
