const std = @import("std");
const oc = @import("../opencode_plugin.zig");

fn hello(alloc: oc.Allocator, input: ?[]const u8) ![]const []const u8 {
    const message = try std.fmt.allocPrint(alloc, "ran:{s}", .{input orelse ""});
    const toasts = try alloc.alloc([]const u8, 1);
    toasts[0] = message;
    return toasts;
}

pub fn main() !void {
    try oc.serveTui(.{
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
