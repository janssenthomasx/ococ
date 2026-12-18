const std = @import("std");
const oc = @import("opencode_plugin");

fn hello(alloc: oc.Allocator, input: ?[]const u8) ![]const []const u8 {
    const message = try std.fmt.allocPrint(alloc, "ran:{s}", .{input orelse ""});
    const toasts = try alloc.alloc([]const u8, 1);
    toasts[0] = message;
    return toasts;
}

pub fn main(init: std.process.Init) !void {
    try oc.serveTui(init.io, .{
        .id = "example.zig.tui",
        .toasts = &.{"hello from zig plugin"},
        .slots = &.{"append:sidebar.content"},
        .commands = &.{.{
            .key = "example.hello",
            .id = "example.hello",
            .title = "Hello",
            .slash = "hello",
            .run = hello,
        }},
    });
}
