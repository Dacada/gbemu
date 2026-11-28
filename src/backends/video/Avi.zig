const std = @import("std");

const This = @This();

const WIDTH = 160;
const HEIGHT = 144;

const FrameBuffer = @import("avi/frame_buffer.zig").FrameBuffer(WIDTH, HEIGHT);
const container = @import("avi/container.zig");
const AviContainer = container.Container(
    FrameBuffer.PixelArray,
    WIDTH,
    HEIGHT,
    &[_]container.Color{
        .{
            .blue = 0xFF,
            .green = 0xFF,
            .red = 0xFF,
        },
        .{
            .blue = 0xAA,
            .green = 0xAA,
            .red = 0xAA,
        },
        .{
            .blue = 0x55,
            .green = 0x55,
            .red = 0x55,
        },
        .{
            .blue = 0x00,
            .green = 0x00,
            .red = 0x00,
        },
    },
);

allocator: ?std.mem.Allocator,
frames: ?std.ArrayList(FrameBuffer.PixelArray),
current: FrameBuffer,

pub inline fn init() This {
    return .{
        .allocator = null,
        .frames = null,
        .current = .{},
    };
}

pub fn setup(self: *This, allocator: std.mem.Allocator) !void {
    self.allocator = allocator;
    self.frames = try std.ArrayList(FrameBuffer.PixelArray).initCapacity(allocator, 1024);
    self.current.reset();
}

pub fn deinit(self: *This) void {
    if (self.frames) |*frames| {
        if (self.allocator) |allocator| {
            frames.deinit(allocator);
        }
    }
}

pub fn submit(self: *This, pixel: u2) void {
    if (self.allocator == null or self.frames == null) {
        @panic("call to submit before call to setup!");
    }

    const full = self.current.push(pixel);
    if (full) {
        self.frames.?.append(self.allocator.?, self.current.pixels) catch {
            @panic("error during submit");
        };
        self.current.reset();
    }
}

pub fn writeToDisk(self: *This, io: std.Io, filename: []const u8) !void {
    if (self.allocator == null or self.frames == null) {
        @panic("call to writeToDisk before call to setup!");
    }

    const content = try AviContainer.makeRiffContainer(self.frames.?.items, self.allocator.?);
    defer self.allocator.?.free(content);

    const file = try std.Io.Dir.createFileAbsolute(io, filename, .{});
    try file.writePositionalAll(io, content, 0);
    file.close(io);
}
