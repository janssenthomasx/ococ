// opencode plugin SDK for TypeScript (Bun runs .ts directly;
// Node >= 22.6 with --experimental-strip-types also works).
// A plugin is an executable named server and/or tui speaking
// NDJSON on stdin/stdout (see ../README.md). No dependencies.

import { createInterface } from "node:readline";

export type Json =
  | null | boolean | number | string | Json[] | { [key: string]: Json };
export type HookRun = (event: any) => any | Promise<any>;
export type ToolRun = (input: any, context: any) => any | Promise<any>;

export class RpcError extends Error {
  type: string;
  data: Json | undefined;
  constructor(type: string, message: string, data?: Json) {
    super(message);
    this.type = type;
    this.data = data;
  }
}

const lines = createInterface({ input: process.stdin });
const queue: string[] = [];
let waiter: ((line: string | null) => void) | null = null;
let ended = false;
lines.on("line", (line) => {
  if (waiter) {
    const resolve = waiter;
    waiter = null;
    resolve(line);
  } else queue.push(line);
});
lines.on("close", () => {
  ended = true;
  if (waiter) {
    const resolve = waiter;
    waiter = null;
    resolve(null);
  }
});

function nextLine() {
  if (queue.length) return Promise.resolve(queue.shift());
  if (ended) return Promise.resolve(null);
  return new Promise((resolve) => (waiter = resolve));
}

process.stdout.on("error", (e: any) => {
  if (e.code !== "EPIPE") throw e;
});

function emit(obj: unknown): void {
  process.stdout.write(JSON.stringify(obj) + "\n");
}

export function emitRpcEvent(rpcID: string, name: string, data: Json): void {
  emit({ event: "rpc.event", rpcID, name, type: `rpc.${rpcID}.${name}`, data });
}

export const base64Encode = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("base64");
export const base64Decode = (text: string): Buffer => Buffer.from(text, "base64");

const stashed: any[] = [];
let nextReverseId = 1;

// Reverse RPC into the host (storage.*, *.list, reloads...).
// Requests arriving while awaiting the reply are stashed and
// served after the current request completes.
export async function callHost(method: string, params: Json = {}): Promise<any> {
  const id = nextReverseId++;
  emit({ reverse_id: id, method, params });
  for (;;) {
    const line = await nextLine();
    if (line === null) throw new Error("host closed");
    let msg;
    try {
      msg = JSON.parse(line);
    } catch {
      continue;
    }
    if (msg.reverse_id === id) {
      if (typeof msg.error === "string") throw new Error(msg.error);
      return msg.result ?? null;
    }
    stashed.push(msg);
  }
}

// Canonical transform snapshot for a seeded registry state
// (the state load param).
export function snapshotOfSeed(state: any): Json {
  const values = (v) =>
    Array.isArray(v) ? v : v && typeof v === "object" ? Object.values(v) : [];
  const field = (name, obj) =>
    obj && typeof obj === "object" && name in obj ? obj[name] : {};
  const agent = field("agent", state);
  const model = field("model", state);
  const snapAgent = { agents: values(field("agents", agent)) };
  if ("default" in agent) snapAgent.default = agent.default;
  const commands = values(field("command", state)).map((cmd) => {
    const entry = { name: field("name", cmd) };
    if (cmd && "description" in cmd) entry.description = cmd.description;
    return entry;
  });
  const providers = values(field("provider", state)).map((rec) => {
    const entry = {
      provider: field("provider", rec),
      models: values(field("models", rec)),
    };
    if (rec && "sourceConnection" in rec)
      entry.sourceConnection = rec.sourceConnection;
    return entry;
  });
  const models = field("models", model);
  const snapModel = {
    models: Object.fromEntries(
      Object.entries(models && typeof models === "object" ? models : {}).map(
        ([pid, ms]) => [pid, values(ms)],
      ),
    ),
  };
  if ("defaultModel" in model) snapModel.defaultModel = model.defaultModel;
  return { agent: snapAgent, command: commands, provider: providers, model: snapModel };
}

export class ServerPlugin {
  id: string;
  hooks: any[] = [];
  tools: any[] = [];
  commands: any[] = [];
  rpcs: Record<string, string[]> = {};
  transforms: () => Json = () => ({});
  artifactProviders: any[] = [];
  artifactDefault: string | null = null;
  vcsProviders: any[] = [];
  vcsDefault: string | null = null;
  worktreeProviders: any[] = [];
  worktreeDefault: string | null = null;
  onLoad: (params: any) => void | Promise<void> = () => {};
  onRpc: (rpcID: string, method: string, input: any) => any = () => {
    throw new RpcError("rpc.internal", "RPC call failed");
  };
  onEvent: (event: any) => void | Promise<void> = () => {};
  onDispose: () => void | Promise<void> = () => {};
  constructor(id: string) {
    this.id = id;
    this.tools = [];
    this.commands = [];
    this.rpcs = {};
    this.transforms = () => ({});
    this.artifactProviders = [];
    this.artifactDefault = null;
    this.vcsProviders = [];
    this.vcsDefault = null;
    this.worktreeProviders = [];
    this.worktreeDefault = null;
    this.onLoad = () => {};
    this.onRpc = () => {
      throw new RpcError("rpc.internal", "RPC call failed");
    };
    this.onEvent = () => {};
    this.onDispose = () => {};
  }
  hook(domain: string, name: string, run: HookRun, providerID: string | null = null) {
    this.hooks.push({ domain, name, providerID, run });
    return run;
  }
  tool(name: string, description: string, run: ToolRun, input: Json | null = null) {
    this.tools.push({ name, description, input, run });
    return run;
  }
  command(name: string, run: (invocation: any) => void | Promise<void>, description: string | null = null) {
    this.commands.push({ name, description, run });
    return run;
  }
  rpc(id: string, methods: string[]) {
    this.rpcs[id] = [...methods];
  }
  artifactProvider(p: any) {
    this.artifactProviders.push({
      capabilities: [], audiences: [], defaultAudience: "",
      prompt: "", hasRead: false, ...p,
    });
  }
  vcsProvider(p: any) {
    this.vcsProviders.push({ name: null, hasInit: false, hasBase: false, ...p });
  }
  worktreeProvider(p: any) {
    this.worktreeProviders.push({ name: null, hasInit: false, hasBase: false, ...p });
  }
  loadResult() {
    const callbacks = (table) =>
      table.map((p) => {
        const entry = { id: p.id, hasInit: p.hasInit, hasBase: p.hasBase };
        if (p.name != null) entry.name = p.name;
        return entry;
      });
    const result = {
      id: this.id,
      hooks: this.hooks.map((h) => {
        const entry = { domain: h.domain, name: h.name };
        if (h.providerID) entry.providerID = h.providerID;
        return entry;
      }),
      tools: this.tools.map((t) => {
        const entry = { name: t.name, description: t.description };
        if (t.input != null) entry.input = t.input;
        return entry;
      }),
      commands: this.commands.map((c) => {
        const entry = { name: c.name };
        if (c.description) entry.description = c.description;
        return entry;
      }),
      rpcs: Object.keys(this.rpcs),
      transforms: this.transforms(),
      artifactProviders: this.artifactProviders.map(({ run, ...rest }) => rest),
      vcsProviders: callbacks(this.vcsProviders),
      worktreeProviders: callbacks(this.worktreeProviders),
    };
    if (this.artifactDefault != null) result.artifactDefault = this.artifactDefault;
    if (this.vcsDefault != null) result.vcsDefault = this.vcsDefault;
    if (this.worktreeDefault != null) result.worktreeDefault = this.worktreeDefault;
    return result;
  }
}

export async function serveServer(plugin: ServerPlugin): Promise<void> {
  let disposed = false;
  const reply = (id, result) => emit({ id, result });
  const replyError = (id, message) => emit({ id, error: String(message) });
  for (;;) {
    let msg;
    if (stashed.length) msg = stashed.shift();
    else {
      const line = await nextLine();
      if (line === null) {
        if (stashed.length) continue;
        return;
      }
      try {
        msg = JSON.parse(line);
      } catch {
        continue;
      }
    }
    const id = msg.id ?? null;
    const params = msg.params ?? {};
    try {
      switch (msg.method) {
        case "load":
          await plugin.onLoad(params);
          reply(id, plugin.loadResult());
          break;
        case "ping":
          reply(id, null);
          break;
        case "hook": {
          let event = params.event ?? {};
          for (const h of plugin.hooks) {
            if (
              h.domain === params.domain &&
              h.name === params.name &&
              (h.providerID == null || h.providerID === params.providerID)
            )
              event = await h.run(event);
          }
          reply(id, event);
          break;
        }
        case "tool": {
          const tool = plugin.tools.find((t) => t.name === params.name);
          if (!tool) replyError(id, `Plugin tool not found: ${params.name}`);
          else reply(id, await tool.run(params.input ?? null, params.context ?? {}));
          break;
        }
        case "command_execute": {
          const cmd = plugin.commands.find((c) => c.name === params.name);
          if (!cmd) replyError(id, `Command not found: ${params.name}`);
          else {
            await cmd.run(params.invocation ?? {});
            reply(id, null);
          }
          break;
        }
        case "artifact_call": {
          const p = plugin.artifactProviders.find((x) => x.id === params.providerID);
          if (!p) replyError(id, `Artifact provider not found: ${params.providerID}`);
          else reply(id, await p.run(params.op ?? "", params.input ?? null));
          break;
        }
        case "vcs_call":
        case "worktree_call": {
          const table =
            msg.method === "vcs_call" ? plugin.vcsProviders : plugin.worktreeProviders;
          const p = table.find((x) => x.id === params.providerID);
          if (!p) replyError(id, `Provider not found: ${params.providerID}`);
          else
            reply(
              id,
              await p.run(params.op ?? "", params.input ?? null, params.abortAfterMs ?? null),
            );
          break;
        }
        case "rpc_call": {
          const rpcID = params.rpcID ?? "";
          const name = params.method ?? "";
          const failure = (e) => {
            const body = { type: e.type, message: e.message };
            if (e.data !== undefined) body.data = e.data;
            reply(id, { ok: false, failure: body });
          };
          if (disposed || !(rpcID in plugin.rpcs))
            failure(new RpcError("rpc.unavailable", `RPC is unavailable: ${rpcID}`));
          else if (!plugin.rpcs[rpcID].includes(name))
            failure(
              new RpcError(
                "rpc.method_not_found",
                `Unknown RPC method: ${rpcID}.${name}`,
              ),
            );
          else {
            try {
              reply(id, { ok: true, result: await plugin.onRpc(rpcID, name, params.input ?? null) });
            } catch (e) {
              failure(
                e instanceof RpcError
                  ? e
                  : new RpcError("rpc.internal", "RPC call failed"),
              );
            }
          }
          break;
        }
        case "emit_event":
          if ("event" in params) await plugin.onEvent(params.event);
          reply(id, null);
          break;
        case "dispose":
          disposed = true;
          await plugin.onDispose();
          reply(id, null);
          break;
        case undefined:
          break;
        default:
          replyError(id, `Unknown plugin method: ${msg.method}`);
      }
    } catch (e) {
      replyError(id, e?.message ?? e);
    }
  }
}

export class TuiPlugin {
  id: string;
  commands: any[] = [];
  toasts: string[] = [];
  slots: string[] = [];
  slotTexts: { placement: string; path: string; text: string }[] = [];
  onCleanup: () => void | Promise<void> = () => {};
  constructor(id: string) {
    this.id = id;
  }
  command(
    key: string,
    run: (input: string | null) => string[] | Promise<string[]>,
    { id = null, title = null, description = null, slash = null }:
      { id?: string | null; title?: string | null;
        description?: string | null; slash?: string | null } = {},
  ) {
    this.commands.push({ key, id, title, description, slash, run });
    return run;
  }
}

export async function serveTui(plugin: TuiPlugin): Promise<void> {
  const slotTexts = plugin.slotTexts;
  emit({
    type: "ready",
    id: plugin.id,
    commands: plugin.commands.map((c) => {
      const entry = { key: c.key, id: c.id, title: c.title, description: c.description };
      if (c.slash) entry.slash = c.slash;
      return entry;
    }),
    bindings: [],
    modes: [],
    toasts: plugin.toasts.map((message) => ({ message })),
    slots: plugin.slots,
    slotTexts,
    pages: [],
  });
  for (;;) {
    const line = await nextLine();
    if (line === null) return;
    let msg;
    try {
      msg = JSON.parse(line);
    } catch {
      continue;
    }
    if (msg.type === "dispatch") {
      const cmd = plugin.commands.find(
        (c) => msg.id === c.key || msg.id === c.id || msg.id === c.slash,
      );
      if (!cmd)
        emit({
          type: "dispatch_result",
          error: `Unknown command: ${msg.id}`,
          toasts: [],
          slotTexts,
        });
      else {
        try {
          const toasts = await cmd.run(msg.input ?? null);
          emit({
            type: "dispatch_result",
            toasts: toasts.map((message) => ({ message })),
            slotTexts,
          });
        } catch (e) {
          emit({
            type: "dispatch_result",
            error: String(e?.message ?? e),
            toasts: [],
            slotTexts,
          });
        }
      }
    } else if (msg.type === "slot_render") {
      emit({ type: "slot_render_result", slotTexts });
    } else if (msg.type === "cleanup") {
      await plugin.onCleanup();
      emit({ type: "cleanup_result" });
      return;
    }
  }
}
