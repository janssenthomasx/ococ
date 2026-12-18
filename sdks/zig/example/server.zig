const std = @import("std");
const oc = @import("opencode_plugin");

fn promptHook(alloc: oc.Allocator, event: oc.Json) !oc.Json {
    var out = event;
    if (oc.get(event, "text")) |text| {
        if (text == .string) {
            try oc.put(alloc, &out, "text", .{
                .string = try std.fmt.allocPrint(alloc, "{s} [zig-plugin]", .{text.string}),
            });
        }
    }
    return out;
}

fn echoTool(alloc: oc.Allocator, input: oc.Json, context: oc.Json) !oc.Json {
    _ = context;
    var out = oc.obj();
    try oc.put(alloc, &out, "output", input);
    try oc.put(alloc, &out, "content", .{
        .string = try std.fmt.allocPrint(alloc, "echo:{s}", .{oc.getString(input, "text")}),
    });
    return out;
}

pub fn main(init: std.process.Init) !void {
    var schema = oc.obj();
    try oc.put(std.heap.page_allocator, &schema, "type", .{ .string = "object" });
    try oc.serveServer(init.io, .{
        .id = "example.zig",
        .hooks = &.{.{ .domain = "session", .name = "prompt", .run = promptHook }},
        .tools = &.{.{
            .name = "echo",
            .description = "Echo input",
            .input = schema,
            .run = echoTool,
        }},
    });
}
