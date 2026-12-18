const std = @import("std");
const oc = @import("../opencode_plugin.zig");

fn promptHook(alloc: oc.Allocator, event: oc.Json) !oc.Json {
    var out = event;
    if (oc.get(event, "text")) |text| {
        if (text == .string) {
            try oc.put(&out, "text", .{
                .string = try std.fmt.allocPrint(alloc, "{s} [zig-plugin]", .{text.string}),
            });
        }
    }
    return out;
}

fn echoTool(alloc: oc.Allocator, input: oc.Json, context: oc.Json) !oc.Json {
    _ = context;
    var out = try oc.obj(alloc);
    try oc.put(&out, "output", input);
    try oc.put(&out, "content", .{
        .string = try std.fmt.allocPrint(alloc, "echo:{s}", .{oc.getString(input, "text")}),
    });
    return out;
}

pub fn main() !void {
    var schema = try oc.obj(std.heap.page_allocator);
    try oc.put(&schema, "type", .{ .string = "object" });
    try oc.serveServer(.{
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
