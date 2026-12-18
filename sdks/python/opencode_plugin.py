"""opencode plugin SDK for Python.

A plugin is an executable named ``server`` and/or ``tui``
speaking NDJSON on stdin/stdout (see ../README.md). Copy this
file next to your plugin main, or vendor it.

Server example::

    from opencode_plugin import ServerPlugin, serve_server

    plugin = ServerPlugin(id="example.python")
    plugin.hook("session", "prompt",
                lambda event: {**event, "text": event.get("text", "") + " [py]"})
    plugin.tool("echo", "Echo input",
                lambda input, context: {"output": input})
    serve_server(plugin)
"""

import base64
import json
import sys
from collections import deque


class RpcError(Exception):
    def __init__(self, type_, message, data=None):
        super().__init__(message)
        self.type = type_
        self.message = message
        self.data = data


def _emit(obj):
    sys.stdout.write(json.dumps(obj, separators=(",", ":")) + "\n")
    sys.stdout.flush()


def emit_rpc_event(rpc_id, name, data):
    _emit({"event": "rpc.event", "rpcID": rpc_id, "name": name,
           "type": "rpc.%s.%s" % (rpc_id, name), "data": data})


def base64_encode(data: bytes) -> str:
    return base64.b64encode(data).decode("ascii")


def base64_decode(text: str) -> bytes:
    return base64.b64decode(text)


_stashed = deque()
_next_reverse_id = [1]


def call_host(method, params=None):
    """Reverse RPC into the host (storage.*, *.list, reloads...)."""
    rid = _next_reverse_id[0]
    _next_reverse_id[0] += 1
    _emit({"reverse_id": rid, "method": method, "params": params or {}})
    while True:
        line = sys.stdin.readline()
        if not line:
            raise RuntimeError("host closed")
        try:
            msg = json.loads(line)
        except ValueError:
            continue
        if msg.get("reverse_id") == rid:
            if isinstance(msg.get("error"), str):
                raise RuntimeError(msg["error"])
            return msg.get("result")
        _stashed.append(msg)


def snapshot_of_seed(state):
    """Canonical transform snapshot for a seeded registry state."""
    def values(v):
        if isinstance(v, dict):
            return list(v.values())
        if isinstance(v, list):
            return v
        return []

    def field(name, obj):
        return obj.get(name, {}) if isinstance(obj, dict) else {}

    agent = field("agent", state)
    model = field("model", state)
    snap_agent = {"agents": values(field("agents", agent))}
    if "default" in agent:
        snap_agent["default"] = agent["default"]
    commands = []
    for cmd in values(field("command", state)):
        entry = {"name": field("name", cmd)}
        if isinstance(cmd, dict) and "description" in cmd:
            entry["description"] = cmd["description"]
        commands.append(entry)
    providers = []
    for rec in values(field("provider", state)):
        entry = {"provider": field("provider", rec),
                 "models": values(field("models", rec))}
        if isinstance(rec, dict) and "sourceConnection" in rec:
            entry["sourceConnection"] = rec["sourceConnection"]
        providers.append(entry)
    models = field("models", model)
    snap_model = {"models": {pid: values(ms) for pid, ms in
                             (models.items() if isinstance(models, dict) else [])}}
    if "defaultModel" in model:
        snap_model["defaultModel"] = model["defaultModel"]
    return {"agent": snap_agent, "command": commands,
            "provider": providers, "model": snap_model}


class ServerPlugin:
    def __init__(self, id):
        self.id = id
        self.hooks = []        # (domain, name, provider_id, run)
        self.tools = []        # (name, description, input_schema, run)
        self.commands = []     # (name, description, run)
        self.rpcs = {}         # rpc_id -> [method names]
        self.transforms = lambda: {}
        self.artifact_providers = []
        self.artifact_default = None
        self.vcs_providers = []
        self.vcs_default = None
        self.worktree_providers = []
        self.worktree_default = None
        self.on_load = lambda params: None
        self.on_rpc = lambda rpc_id, method, input: (_ for _ in ()).throw(
            RpcError("rpc.internal", "RPC call failed"))
        self.on_event = lambda event: None
        self.on_dispose = lambda: None

    def hook(self, domain, name, run=None, provider_id=None):
        if run is None:  # decorator form
            return lambda fn: self.hook(domain, name, fn, provider_id)
        self.hooks.append((domain, name, provider_id, run))
        return run

    def tool(self, name, description, run=None, input_schema=None):
        if run is None:
            return lambda fn: self.tool(name, description, fn, input_schema)
        self.tools.append((name, description, input_schema, run))
        return run

    def command(self, name, run=None, description=None):
        if run is None:
            return lambda fn: self.command(name, fn, description)
        self.commands.append((name, description, run))
        return run

    def rpc(self, rpc_id, methods):
        self.rpcs[rpc_id] = list(methods)

    def artifact_provider(self, id, name, run, capabilities=(), audiences=(),
                          default_audience="", prompt="", has_read=False):
        self.artifact_providers.append({
            "id": id, "name": name, "capabilities": list(capabilities),
            "audiences": list(audiences),
            "defaultAudience": default_audience, "prompt": prompt,
            "hasRead": has_read, "_run": run})

    def _callback_provider(self, table, id, run, name=None,
                           has_init=False, has_base=False):
        table.append({"id": id, "name": name, "hasInit": has_init,
                      "hasBase": has_base, "_run": run})

    def vcs_provider(self, id, run, **kw):
        self._callback_provider(self.vcs_providers, id, run, **kw)

    def worktree_provider(self, id, run, **kw):
        self._callback_provider(self.worktree_providers, id, run, **kw)

    def _load_result(self):
        def callbacks(table):
            out = []
            for p in table:
                entry = {"id": p["id"], "hasInit": p["hasInit"],
                         "hasBase": p["hasBase"]}
                if p["name"] is not None:
                    entry["name"] = p["name"]
                out.append(entry)
            return out

        result = {
            "id": self.id,
            "hooks": [dict(domain=d, name=n,
                           **({"providerID": pid} if pid else {}))
                      for d, n, pid, _ in self.hooks],
            "tools": [dict(name=n, description=d,
                           **({"input": s} if s is not None else {}))
                      for n, d, s, _ in self.tools],
            "commands": [dict(name=n,
                              **({"description": d} if d else {}))
                         for n, d, _ in self.commands],
            "rpcs": list(self.rpcs),
            "transforms": self.transforms(),
            "artifactProviders": [
                {k: v for k, v in p.items() if not k.startswith("_")}
                for p in self.artifact_providers],
            "vcsProviders": callbacks(self.vcs_providers),
            "worktreeProviders": callbacks(self.worktree_providers),
        }
        for key, value in (("artifactDefault", self.artifact_default),
                           ("vcsDefault", self.vcs_default),
                           ("worktreeDefault", self.worktree_default)):
            if value is not None:
                result[key] = value
        return result


def serve_server(plugin):
    disposed = [False]

    def reply(rid, result):
        _emit({"id": rid, "result": result})

    def reply_error(rid, message):
        _emit({"id": rid, "error": str(message)})

    def handle(msg):
        rid = msg.get("id")
        params = msg.get("params") or {}
        method = msg.get("method")
        if method == "load":
            plugin.on_load(params)
            reply(rid, plugin._load_result())
        elif method == "ping":
            reply(rid, None)
        elif method == "hook":
            event = params.get("event") or {}
            for domain, name, pid, run in plugin.hooks:
                if (domain == params.get("domain")
                        and name == params.get("name")
                        and (pid is None or pid == params.get("providerID"))):
                    event = run(event)
            reply(rid, event)
        elif method == "tool":
            for name, _d, _s, run in plugin.tools:
                if name == params.get("name"):
                    reply(rid, run(params.get("input"),
                                   params.get("context") or {}))
                    return
            reply_error(rid, "Plugin tool not found: %s" % params.get("name"))
        elif method == "command_execute":
            for name, _d, run in plugin.commands:
                if name == params.get("name"):
                    run(params.get("invocation") or {})
                    reply(rid, None)
                    return
            reply_error(rid, "Command not found: %s" % params.get("name"))
        elif method == "artifact_call":
            for p in plugin.artifact_providers:
                if p["id"] == params.get("providerID"):
                    reply(rid, p["_run"](params.get("op", ""),
                                         params.get("input")))
                    return
            reply_error(rid, "Artifact provider not found: %s"
                        % params.get("providerID"))
        elif method in ("vcs_call", "worktree_call"):
            table = (plugin.vcs_providers if method == "vcs_call"
                     else plugin.worktree_providers)
            for p in table:
                if p["id"] == params.get("providerID"):
                    reply(rid, p["_run"](params.get("op", ""),
                                         params.get("input"),
                                         params.get("abortAfterMs")))
                    return
            reply_error(rid, "Provider not found: %s"
                        % params.get("providerID"))
        elif method == "rpc_call":
            rpc_id = params.get("rpcID", "")
            name = params.get("method", "")

            def failure(err):
                body = {"type": err.type, "message": err.message}
                if err.data is not None:
                    body["data"] = err.data
                reply(rid, {"ok": False, "failure": body})

            if disposed[0] or rpc_id not in plugin.rpcs:
                failure(RpcError("rpc.unavailable",
                                 "RPC is unavailable: %s" % rpc_id))
            elif name not in plugin.rpcs[rpc_id]:
                failure(RpcError("rpc.method_not_found",
                                 "Unknown RPC method: %s.%s" % (rpc_id, name)))
            else:
                try:
                    result = plugin.on_rpc(rpc_id, name, params.get("input"))
                except RpcError as err:
                    failure(err)
                except Exception:
                    failure(RpcError("rpc.internal", "RPC call failed"))
                else:
                    reply(rid, {"ok": True, "result": result})
        elif method == "emit_event":
            if "event" in params:
                plugin.on_event(params["event"])
            reply(rid, None)
        elif method == "dispose":
            disposed[0] = True
            plugin.on_dispose()
            reply(rid, None)
        elif method is not None:
            reply_error(rid, "Unknown plugin method: %s" % method)

    while True:
        if _stashed:
            msg = _stashed.popleft()
        else:
            line = sys.stdin.readline()
            if not line:
                if _stashed:
                    continue
                return
            try:
                msg = json.loads(line)
            except ValueError:
                continue
        try:
            handle(msg)
        except Exception as exc:  # handler defect -> error reply
            reply_error(msg.get("id"), exc)


class TuiPlugin:
    def __init__(self, id):
        self.id = id
        self.commands = []  # (key, id, title, description, slash, run)
        self.toasts = []
        self.slots = []
        self.slot_texts = []  # (placement, path, text)
        self.on_cleanup = lambda: None

    def command(self, key, run=None, id=None, title=None, description=None,
                slash=None):
        if run is None:
            return lambda fn: self.command(key, fn, id, title, description,
                                           slash)
        self.commands.append((key, id, title, description, slash, run))
        return run


def serve_tui(plugin):
    slot_texts = [{"placement": p, "path": path, "text": t}
                  for p, path, t in plugin.slot_texts]
    _emit({
        "type": "ready", "id": plugin.id,
        "commands": [dict(key=k, id=i, title=t, description=d,
                          **({"slash": s} if s else {}))
                     for k, i, t, d, s, _ in plugin.commands],
        "bindings": [], "modes": [],
        "toasts": [{"message": m} for m in plugin.toasts],
        "slots": list(plugin.slots), "slotTexts": slot_texts, "pages": [],
    })
    while True:
        line = sys.stdin.readline()
        if not line:
            return
        try:
            msg = json.loads(line)
        except ValueError:
            continue
        kind = msg.get("type")
        if kind == "dispatch":
            cid = msg.get("id", "")
            for key, i, _t, _d, slash, run in plugin.commands:
                if cid in (key, i, slash):
                    try:
                        toasts = run(msg.get("input"))
                    except Exception as exc:
                        _emit({"type": "dispatch_result", "error": str(exc),
                               "toasts": [], "slotTexts": slot_texts})
                    else:
                        _emit({"type": "dispatch_result",
                               "toasts": [{"message": m} for m in toasts],
                               "slotTexts": slot_texts})
                    break
            else:
                _emit({"type": "dispatch_result",
                       "error": "Unknown command: %s" % cid,
                       "toasts": [], "slotTexts": slot_texts})
        elif kind == "slot_render":
            _emit({"type": "slot_render_result", "slotTexts": slot_texts})
        elif kind == "cleanup":
            plugin.on_cleanup()
            _emit({"type": "cleanup_result"})
            return
