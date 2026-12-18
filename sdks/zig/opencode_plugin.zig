//! opencode plugin SDK for Zig (single file, std only).
//!
//! A plugin is an executable named `server` and/or `tui`
//! speaking NDJSON on stdin/stdout (see ../README.md).
//! Wire values are std.json.Value; callbacks allocate from
//! the per-message arena passed in and return the reply
//! value, or error.PluginError with `last_error` set.

const std = @import("std");

pub const Json = std.json.Value;
pub const Allocator = std.mem.Allocator;

pub var last_error: []const u8 = "error";

fn fail(message: []const u8) error{PluginError} {
    last_error = message;
    return error.PluginError;
}

pub fn obj(alloc: Allocator) !Json {
    return .{ .object = std.json.ObjectMap.init(alloc) };
}

pub fn put(value: *Json, key: []const u8, field: Json) !void {
    try value.object.put(key, field);
}

pub fn get(value: Json, key: []const u8) ?Json {
    return switch (value) {
        .object => |map| map.get(key),
        else => null,
    };
}

pub fn getString(value: Json, key: []const u8) []const u8 {
    const field = get(value, key) orelse return "";
    return switch (field) {
        .string => |s| s,
        else => "",
    };
}

fn writeJson(writer: anytype, value: Json) !void {
    switch (value) {
        .null => try writer.writeAll("null"),
        .bool => |b| try writer.writeAll(if (b) "true" else "false"),
        .integer => |n| try writer.print("{d}", .{n}),
        .float => |n| try writer.print("{d}", .{n}),
        .number_string => |s| try writer.writeAll(s),
        .string => |s| try writeString(writer, s),
        .array => |items| {
            try writer.writeAll("[");
            for (items.items, 0..) |item, i| {
                if (i > 0) try writer.writeAll(",");
                try writeJson(writer, item);
            }
            try writer.writeAll("]");
        },
        .object => |map| {
            try writer.writeAll("{");
            var it = map.iterator();
            var first = true;
            while (it.next()) |entry| {
                if (!first) try writer.writeAll(",");
                first = false;
                try writeString(writer, entry.key_ptr.*);
                try writer.writeAll(":");
                try writeJson(writer, entry.value_ptr.*);
            }
            try writer.writeAll("}");
        },
    }
}

fn writeString(writer: anytype, s: []const u8) !void {
    try writer.writeAll("\"");
    for (s) |c| {
        switch (c) {
            '"' => try writer.writeAll("\\\""),
            '\\' => try writer.writeAll("\\\\"),
            '\n' => try writer.writeAll("\\n"),
            '\r' => try writer.writeAll("\\r"),
            '\t' => try writer.writeAll("\\t"),
            else => if (c < 0x20)
                try writer.print("\\u{x:0>4}", .{c})
            else
                try writer.writeByte(c),
        }
    }
    try writer.writeAll("\"");
}

fn emit(alloc: Allocator, value: Json) !void {
    var buffer = std.ArrayList(u8).init(alloc);
    try writeJson(buffer.writer(), value);
    try buffer.append('\n');
    try std.io.getStdOut().writeAll(buffer.items);
}

var stashed: std.ArrayList(Json) = undefined;
var stashed_ready = false;
var next_reverse_id: i64 = 1;

fn readLine(alloc: Allocator) !?[]u8 {
    const stdin = std.io.getStdIn().reader();
    return stdin.readUntilDelimiterOrEofAlloc(alloc, '\n', 64 * 1024 * 1024);
}

fn nextMessage(alloc: Allocator) !?Json {
    if (stashed_ready and stashed.items.len > 0) {
        return stashed.orderedRemove(0);
    }
    while (true) {
        const line = (try readLine(alloc)) orelse return null;
        const parsed = std.json.parseFromSlice(Json, alloc, line, .{}) catch continue;
        return parsed.value;
    }
}

pub fn emitRpcEvent(alloc: Allocator, rpc_id: []const u8, name: []const u8, data: Json) !void {
    var event = try obj(alloc);
    try put(&event, "event", .{ .string = "rpc.event" });
    try put(&event, "rpcID", .{ .string = rpc_id });
    try put(&event, "name", .{ .string = name });
    try put(&event, "type", .{ .string = try std.fmt.allocPrint(alloc, "rpc.{s}.{s}", .{ rpc_id, name }) });
    try put(&event, "data", data);
    try emit(alloc, event);
}

/// Reverse RPC into the host. Requests arriving while
/// awaiting the reply are stashed for the main loop.
pub fn callHost(alloc: Allocator, method: []const u8, params: Json) !Json {
    const id = next_reverse_id;
    next_reverse_id += 1;
    var request = try obj(alloc);
    try put(&request, "reverse_id", .{ .integer = id });
    try put(&request, "method", .{ .string = method });
    try put(&request, "params", params);
    try emit(alloc, request);
    while (true) {
        const line = (try readLine(alloc)) orelse return fail("host closed");
        const parsed = std.json.parseFromSlice(Json, alloc, line, .{}) catch continue;
        const msg = parsed.value;
        if (get(msg, "reverse_id")) |rid| {
            if (rid == .integer and rid.integer == id) {
                if (get(msg, "error")) |err| {
                    if (err == .string) return fail(err.string);
                }
                return get(msg, "result") orelse .null;
            }
        }
        if (!stashed_ready) {
            stashed = std.ArrayList(Json).init(std.heap.page_allocator);
            stashed_ready = true;
        }
        try stashed.append(msg);
    }
}

pub fn base64Encode(alloc: Allocator, data: []const u8) ![]u8 {
    const encoder = std.base64.standard.Encoder;
    const out = try alloc.alloc(u8, encoder.calcSize(data.len));
    return encoder.encode(out, data);
}

pub fn base64Decode(alloc: Allocator, text: []const u8) ![]u8 {
    const decoder = std.base64.standard.Decoder;
    const out = try alloc.alloc(u8, try decoder.calcSizeForSlice(text));
    try decoder.decode(out, text);
    return out;
}

fn values(alloc: Allocator, value: ?Json) !Json {
    var out = Json{ .array = std.json.Array.init(alloc) };
    if (value) |v| switch (v) {
        .array => |items| try out.array.appendSlice(items.items),
        .object => |map| {
            var it = map.iterator();
            while (it.next()) |entry| try out.array.append(entry.value_ptr.*);
        },
        else => {},
    };
    return out;
}

/// Canonical transform snapshot for a seeded registry state.
pub fn snapshotOfSeed(alloc: Allocator, state: Json) !Json {
    const agent = get(state, "agent") orelse try obj(alloc);
    const model = get(state, "model") orelse try obj(alloc);
    var snap = try obj(alloc);

    var snap_agent = try obj(alloc);
    try put(&snap_agent, "agents", try values(alloc, get(agent, "agents")));
    if (get(agent, "default")) |d| try put(&snap_agent, "default", d);
    try put(&snap, "agent", snap_agent);

    var commands = Json{ .array = std.json.Array.init(alloc) };
    const seed_commands = try values(alloc, get(state, "command"));
    for (seed_commands.array.items) |cmd| {
        var entry = try obj(alloc);
        try put(&entry, "name", get(cmd, "name") orelse try obj(alloc));
        if (get(cmd, "description")) |d| try put(&entry, "description", d);
        try commands.array.append(entry);
    }
    try put(&snap, "command", commands);

    var providers = Json{ .array = std.json.Array.init(alloc) };
    const seed_providers = try values(alloc, get(state, "provider"));
    for (seed_providers.array.items) |rec| {
        var entry = try obj(alloc);
        try put(&entry, "provider", get(rec, "provider") orelse try obj(alloc));
        try put(&entry, "models", try values(alloc, get(rec, "models")));
        if (get(rec, "sourceConnection")) |c| try put(&entry, "sourceConnection", c);
        try providers.array.append(entry);
    }
    try put(&snap, "provider", providers);

    var snap_model = try obj(alloc);
    var models = try obj(alloc);
    if (get(model, "models")) |seed_models| {
        if (seed_models == .object) {
            var it = seed_models.object.iterator();
            while (it.next()) |entry| {
                try put(&models, entry.key_ptr.*, try values(alloc, entry.value_ptr.*));
            }
        }
    }
    try put(&snap_model, "models", models);
    if (get(model, "defaultModel")) |d| try put(&snap_model, "defaultModel", d);
    try put(&snap, "model", snap_model);
    return snap;
}

// ---------- server plugin ----------

pub const RpcError = struct {
    type: []const u8,
    message: []const u8,
    data: ?Json = null,
};

pub var last_rpc_error: RpcError = .{ .type = "rpc.internal", .message = "RPC call failed" };

pub const Hook = struct {
    domain: []const u8,
    name: []const u8,
    provider_id: ?[]const u8 = null,
    run: *const fn (alloc: Allocator, event: Json) anyerror!Json,
};

pub const Tool = struct {
    name: []const u8,
    description: []const u8,
    input: ?Json = null,
    run: *const fn (alloc: Allocator, input: Json, context: Json) anyerror!Json,
};

pub const Command = struct {
    name: []const u8,
    description: ?[]const u8 = null,
    run: *const fn (alloc: Allocator, invocation: Json) anyerror!void,
};

pub const Rpc = struct {
    id: []const u8,
    methods: []const []const u8,
};

pub const ArtifactProvider = struct {
    id: []const u8,
    name: []const u8,
    capabilities: []const []const u8 = &.{},
    audiences: []const []const u8 = &.{},
    default_audience: []const u8 = "",
    prompt: []const u8 = "",
    has_read: bool = false,
    run: *const fn (alloc: Allocator, op: []const u8, input: Json) anyerror!Json,
};

pub const CallbackProvider = struct {
    id: []const u8,
    name: ?[]const u8 = null,
    has_init: bool = false,
    has_base: bool = false,
    run: *const fn (alloc: Allocator, op: []const u8, input: Json, abort_after_ms: ?i64) anyerror!Json,
};

pub const ServerPlugin = struct {
    id: []const u8,
    hooks: []const Hook = &.{},
    tools: []const Tool = &.{},
    commands: []const Command = &.{},
    rpcs: []const Rpc = &.{},
    transforms: ?*const fn (alloc: Allocator) anyerror!Json = null,
    artifact_providers: []const ArtifactProvider = &.{},
    artifact_default: ?[]const u8 = null,
    vcs_providers: []const CallbackProvider = &.{},
    vcs_default: ?[]const u8 = null,
    worktree_providers: []const CallbackProvider = &.{},
    worktree_default: ?[]const u8 = null,
    on_load: ?*const fn (alloc: Allocator, params: Json) anyerror!void = null,
    on_rpc: ?*const fn (alloc: Allocator, rpc_id: []const u8, method: []const u8, input: Json) anyerror!Json = null,
    on_event: ?*const fn (alloc: Allocator, event: Json) void = null,
    on_dispose: ?*const fn () void = null,
};

fn stringArray(alloc: Allocator, values_: []const []const u8) !Json {
    var out = Json{ .array = std.json.Array.init(alloc) };
    for (values_) |v| try out.array.append(.{ .string = v });
    return out;
}

fn loadResult(alloc: Allocator, plugin: ServerPlugin) !Json {
    var result = try obj(alloc);
    try put(&result, "id", .{ .string = plugin.id });
    var hooks = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.hooks) |h| {
        var entry = try obj(alloc);
        try put(&entry, "domain", .{ .string = h.domain });
        try put(&entry, "name", .{ .string = h.name });
        if (h.provider_id) |pid| try put(&entry, "providerID", .{ .string = pid });
        try hooks.array.append(entry);
    }
    try put(&result, "hooks", hooks);
    var tools = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.tools) |t| {
        var entry = try obj(alloc);
        try put(&entry, "name", .{ .string = t.name });
        try put(&entry, "description", .{ .string = t.description });
        if (t.input) |input| try put(&entry, "input", input);
        try tools.array.append(entry);
    }
    try put(&result, "tools", tools);
    var commands = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.commands) |c| {
        var entry = try obj(alloc);
        try put(&entry, "name", .{ .string = c.name });
        if (c.description) |d| try put(&entry, "description", .{ .string = d });
        try commands.array.append(entry);
    }
    try put(&result, "commands", commands);
    var rpcs = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.rpcs) |r| try rpcs.array.append(.{ .string = r.id });
    try put(&result, "rpcs", rpcs);
    try put(&result, "transforms", if (plugin.transforms) |f| try f(alloc) else try obj(alloc));
    var artifacts = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.artifact_providers) |a| {
        var entry = try obj(alloc);
        try put(&entry, "id", .{ .string = a.id });
        try put(&entry, "name", .{ .string = a.name });
        try put(&entry, "capabilities", try stringArray(alloc, a.capabilities));
        try put(&entry, "audiences", try stringArray(alloc, a.audiences));
        try put(&entry, "defaultAudience", .{ .string = a.default_audience });
        try put(&entry, "prompt", .{ .string = a.prompt });
        try put(&entry, "hasRead", .{ .bool = a.has_read });
        try artifacts.array.append(entry);
    }
    try put(&result, "artifactProviders", artifacts);
    inline for (.{ "vcsProviders", "worktreeProviders" }) |key| {
        const table = if (std.mem.eql(u8, key, "vcsProviders")) plugin.vcs_providers else plugin.worktree_providers;
        var out = Json{ .array = std.json.Array.init(alloc) };
        for (table) |c| {
            var entry = try obj(alloc);
            try put(&entry, "id", .{ .string = c.id });
            try put(&entry, "hasInit", .{ .bool = c.has_init });
            try put(&entry, "hasBase", .{ .bool = c.has_base });
            if (c.name) |name| try put(&entry, "name", .{ .string = name });
            try out.array.append(entry);
        }
        try put(&result, key, out);
    }
    if (plugin.artifact_default) |d| try put(&result, "artifactDefault", .{ .string = d });
    if (plugin.vcs_default) |d| try put(&result, "vcsDefault", .{ .string = d });
    if (plugin.worktree_default) |d| try put(&result, "worktreeDefault", .{ .string = d });
    return result;
}

fn reply(alloc: Allocator, id: Json, result: Json) !void {
    var msg = try obj(alloc);
    try put(&msg, "id", id);
    try put(&msg, "result", result);
    try emit(alloc, msg);
}

fn replyError(alloc: Allocator, id: Json, message: []const u8) !void {
    var msg = try obj(alloc);
    try put(&msg, "id", id);
    try put(&msg, "error", .{ .string = message });
    try emit(alloc, msg);
}

pub fn serveServer(plugin: ServerPlugin) !void {
    var disposed = false;
    while (true) {
        var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
        defer arena.deinit();
        const alloc = arena.allocator();
        const msg = (try nextMessage(alloc)) orelse {
            if (stashed_ready and stashed.items.len > 0) continue;
            return;
        };
        const id = get(msg, "id") orelse .null;
        const params = get(msg, "params") orelse try obj(alloc);
        const input = get(params, "input") orelse .null;
        const method = getString(msg, "method");
        if (std.mem.eql(u8, method, "load")) {
            if (plugin.on_load) |on_load| {
                on_load(alloc, params) catch {
                    try replyError(alloc, id, last_error);
                    continue;
                };
            }
            try reply(alloc, id, try loadResult(alloc, plugin));
        } else if (std.mem.eql(u8, method, "ping")) {
            try reply(alloc, id, .null);
        } else if (std.mem.eql(u8, method, "hook")) {
            var event = get(params, "event") orelse try obj(alloc);
            var failed = false;
            for (plugin.hooks) |hook| {
                const provider_ok = hook.provider_id == null or
                    (get(params, "providerID") != null and
                        std.mem.eql(u8, hook.provider_id.?, getString(params, "providerID")));
                if (std.mem.eql(u8, hook.domain, getString(params, "domain")) and
                    std.mem.eql(u8, hook.name, getString(params, "name")) and provider_ok)
                {
                    event = hook.run(alloc, event) catch {
                        failed = true;
                        break;
                    };
                }
            }
            if (failed) try replyError(alloc, id, last_error) else try reply(alloc, id, event);
        } else if (std.mem.eql(u8, method, "tool")) {
            const name = getString(params, "name");
            var found = false;
            for (plugin.tools) |tool| {
                if (std.mem.eql(u8, tool.name, name)) {
                    found = true;
                    const context = get(params, "context") orelse try obj(alloc);
                    if (tool.run(alloc, input, context)) |result| {
                        try reply(alloc, id, result);
                    } else |_| {
                        try replyError(alloc, id, last_error);
                    }
                }
            }
            if (!found)
                try replyError(alloc, id, try std.fmt.allocPrint(alloc, "Plugin tool not found: {s}", .{name}));
        } else if (std.mem.eql(u8, method, "command_execute")) {
            const name = getString(params, "name");
            var found = false;
            for (plugin.commands) |command| {
                if (std.mem.eql(u8, command.name, name)) {
                    found = true;
                    const invocation = get(params, "invocation") orelse try obj(alloc);
                    if (command.run(alloc, invocation)) {
                        try reply(alloc, id, .null);
                    } else |_| {
                        try replyError(alloc, id, last_error);
                    }
                }
            }
            if (!found)
                try replyError(alloc, id, try std.fmt.allocPrint(alloc, "Command not found: {s}", .{name}));
        } else if (std.mem.eql(u8, method, "artifact_call")) {
            const pid = getString(params, "providerID");
            var found = false;
            for (plugin.artifact_providers) |provider| {
                if (std.mem.eql(u8, provider.id, pid)) {
                    found = true;
                    if (provider.run(alloc, getString(params, "op"), input)) |result| {
                        try reply(alloc, id, result);
                    } else |_| {
                        try replyError(alloc, id, last_error);
                    }
                }
            }
            if (!found)
                try replyError(alloc, id, try std.fmt.allocPrint(alloc, "Artifact provider not found: {s}", .{pid}));
        } else if (std.mem.eql(u8, method, "vcs_call") or std.mem.eql(u8, method, "worktree_call")) {
            const table = if (std.mem.eql(u8, method, "vcs_call")) plugin.vcs_providers else plugin.worktree_providers;
            const pid = getString(params, "providerID");
            var found = false;
            for (table) |provider| {
                if (std.mem.eql(u8, provider.id, pid)) {
                    found = true;
                    const abort: ?i64 = if (get(params, "abortAfterMs")) |v|
                        (if (v == .integer) v.integer else null)
                    else
                        null;
                    if (provider.run(alloc, getString(params, "op"), input, abort)) |result| {
                        try reply(alloc, id, result);
                    } else |_| {
                        try replyError(alloc, id, last_error);
                    }
                }
            }
            if (!found)
                try replyError(alloc, id, try std.fmt.allocPrint(alloc, "Provider not found: {s}", .{pid}));
        } else if (std.mem.eql(u8, method, "rpc_call")) {
            const rpc_id = getString(params, "rpcID");
            const name = getString(params, "method");
            var methods: ?[]const []const u8 = null;
            for (plugin.rpcs) |rpc| {
                if (std.mem.eql(u8, rpc.id, rpc_id)) methods = rpc.methods;
            }
            const failure = struct {
                fn send(a: Allocator, rid: Json, e: RpcError) !void {
                    var body = try obj(a);
                    try put(&body, "type", .{ .string = e.type });
                    try put(&body, "message", .{ .string = e.message });
                    if (e.data) |data| try put(&body, "data", data);
                    var out = try obj(a);
                    try put(&out, "ok", .{ .bool = false });
                    try put(&out, "failure", body);
                    try reply(a, rid, out);
                }
            }.send;
            if (disposed or methods == null) {
                try failure(alloc, id, .{
                    .type = "rpc.unavailable",
                    .message = try std.fmt.allocPrint(alloc, "RPC is unavailable: {s}", .{rpc_id}),
                });
            } else if (!contains(methods.?, name)) {
                try failure(alloc, id, .{
                    .type = "rpc.method_not_found",
                    .message = try std.fmt.allocPrint(alloc, "Unknown RPC method: {s}.{s}", .{ rpc_id, name }),
                });
            } else if (plugin.on_rpc) |on_rpc| {
                if (on_rpc(alloc, rpc_id, name, input)) |result| {
                    var out = try obj(alloc);
                    try put(&out, "ok", .{ .bool = true });
                    try put(&out, "result", result);
                    try reply(alloc, id, out);
                } else |_| {
                    try failure(alloc, id, last_rpc_error);
                }
            } else {
                try failure(alloc, id, .{ .type = "rpc.internal", .message = "RPC call failed" });
            }
        } else if (std.mem.eql(u8, method, "emit_event")) {
            if (get(params, "event")) |event| {
                if (plugin.on_event) |on_event| on_event(alloc, event);
            }
            try reply(alloc, id, .null);
        } else if (std.mem.eql(u8, method, "dispose")) {
            disposed = true;
            if (plugin.on_dispose) |on_dispose| on_dispose();
            try reply(alloc, id, .null);
        } else if (method.len == 0) {
            // no method: ignore, as the OCaml SDK does
        } else {
            try replyError(alloc, id, try std.fmt.allocPrint(alloc, "Unknown plugin method: {s}", .{method}));
        }
    }
}

fn contains(values: []const []const u8, want: []const u8) bool {
    for (values) |v| {
        if (std.mem.eql(u8, v, want)) return true;
    }
    return false;
}

// ---------- TUI plugin ----------

pub const TuiCommand = struct {
    key: []const u8,
    id: ?[]const u8 = null,
    title: ?[]const u8 = null,
    description: ?[]const u8 = null,
    slash: ?[]const u8 = null,
    run: *const fn (alloc: Allocator, input: ?[]const u8) anyerror![]const []const u8,
};

pub const SlotText = struct {
    placement: []const u8,
    path: []const u8,
    text: []const u8,
};

pub const TuiPlugin = struct {
    id: []const u8,
    commands: []const TuiCommand = &.{},
    toasts: []const []const u8 = &.{},
    slots: []const []const u8 = &.{},
    slot_texts: []const SlotText = &.{},
    on_cleanup: ?*const fn () void = null,
};

fn slotTextsJson(alloc: Allocator, plugin: TuiPlugin) !Json {
    var out = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.slot_texts) |s| {
        var entry = try obj(alloc);
        try put(&entry, "placement", .{ .string = s.placement });
        try put(&entry, "path", .{ .string = s.path });
        try put(&entry, "text", .{ .string = s.text });
        try out.array.append(entry);
    }
    return out;
}

pub fn serveTui(plugin: TuiPlugin) !void {
    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();
    const alloc = arena.allocator();
    const slot_texts = try slotTextsJson(alloc, plugin);
    var ready = try obj(alloc);
    try put(&ready, "type", .{ .string = "ready" });
    try put(&ready, "id", .{ .string = plugin.id });
    var commands = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.commands) |c| {
        var entry = try obj(alloc);
        try put(&entry, "key", .{ .string = c.key });
        try put(&entry, "id", if (c.id) |v| Json{ .string = v } else .null);
        try put(&entry, "title", if (c.title) |v| Json{ .string = v } else .null);
        try put(&entry, "description", if (c.description) |v| Json{ .string = v } else .null);
        if (c.slash) |slash| try put(&entry, "slash", .{ .string = slash });
        try commands.array.append(entry);
    }
    try put(&ready, "commands", commands);
    try put(&ready, "bindings", Json{ .array = std.json.Array.init(alloc) });
    try put(&ready, "modes", Json{ .array = std.json.Array.init(alloc) });
    var toasts = Json{ .array = std.json.Array.init(alloc) };
    for (plugin.toasts) |message| {
        var entry = try obj(alloc);
        try put(&entry, "message", .{ .string = message });
        try toasts.array.append(entry);
    }
    try put(&ready, "toasts", toasts);
    try put(&ready, "slots", try stringArray(alloc, plugin.slots));
    try put(&ready, "slotTexts", slot_texts);
    try put(&ready, "pages", Json{ .array = std.json.Array.init(alloc) });
    try emit(alloc, ready);

    while (true) {
        const msg = (try nextMessage(alloc)) orelse return;
        const kind = getString(msg, "type");
        if (std.mem.eql(u8, kind, "dispatch")) {
            const cid = getString(msg, "id");
            const input: ?[]const u8 = if (get(msg, "input")) |v|
                (if (v == .string) v.string else null)
            else
                null;
            var out = try obj(alloc);
            try put(&out, "type", .{ .string = "dispatch_result" });
            var found = false;
            for (plugin.commands) |command| {
                const matches = std.mem.eql(u8, cid, command.key) or
                    (command.id != null and std.mem.eql(u8, cid, command.id.?)) or
                    (command.slash != null and std.mem.eql(u8, cid, command.slash.?));
                if (matches) {
                    found = true;
                    if (command.run(alloc, input)) |messages| {
                        var toast_json = Json{ .array = std.json.Array.init(alloc) };
                        for (messages) |message| {
                            var entry = try obj(alloc);
                            try put(&entry, "message", .{ .string = message });
                            try toast_json.array.append(entry);
                        }
                        try put(&out, "toasts", toast_json);
                    } else |_| {
                        try put(&out, "error", .{ .string = last_error });
                        try put(&out, "toasts", Json{ .array = std.json.Array.init(alloc) });
                    }
                }
            }
            if (!found) {
                try put(&out, "error", .{ .string = try std.fmt.allocPrint(alloc, "Unknown command: {s}", .{cid}) });
                try put(&out, "toasts", Json{ .array = std.json.Array.init(alloc) });
            }
            try put(&out, "slotTexts", slot_texts);
            try emit(alloc, out);
        } else if (std.mem.eql(u8, kind, "slot_render")) {
            var out = try obj(alloc);
            try put(&out, "type", .{ .string = "slot_render_result" });
            try put(&out, "slotTexts", slot_texts);
            try emit(alloc, out);
        } else if (std.mem.eql(u8, kind, "cleanup")) {
            if (plugin.on_cleanup) |on_cleanup| on_cleanup();
            var out = try obj(alloc);
            try put(&out, "type", .{ .string = "cleanup_result" });
            try emit(alloc, out);
            return;
        }
    }
}
