const std = @import("std");

const This = @This();

const WIDTH = 160;
const HEIGHT = 144;

const FrameBuffer = @import("gif/frame_buffer.zig").FrameBuffer(WIDTH, HEIGHT);
const encoder = @import("gif/encoder.zig");
const GifEncoder = encoder.Encoder(
    FrameBuffer.PixelArray,
    WIDTH,
    HEIGHT,
    &[_]encoder.Color{
        .{
            .red = 0xFF,
            .green = 0xFF,
            .blue = 0xFF,
        },
        .{
            .red = 0xAA,
            .green = 0xAA,
            .blue = 0xAA,
        },
        .{
            .red = 0x55,
            .green = 0x55,
            .blue = 0x55,
        },
        .{
            .red = 0x00,
            .green = 0x00,
            .blue = 0x00,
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

    self.current.push(pixel);
    self.handleFullFrame();
}

fn handleFullFrame(self: *This) void {
    if (self.current.full()) {
        self.frames.?.append(self.allocator.?, self.current.pixels) catch {
            @panic("error during submit");
        };
        self.current.reset();
    }
}

pub fn reset(self: *This) void {
    if (self.frames) |*frames| {
        frames.clearRetainingCapacity();
    }
    self.current.reset();
}

pub fn writeToDisk(self: *This, io: std.Io, filename: []const u8) !void {
    if (self.allocator == null or self.frames == null) {
        @panic("call to writeToDisk before call to setup!");
    }

    self.handleFullFrame();

    const content = try GifEncoder.encode(self.allocator.?, self.frames.?.items);
    defer self.allocator.?.free(content);

    const file = try std.Io.Dir.createFileAbsolute(io, filename, .{});
    try file.writePositionalAll(io, content, 0);
    file.close(io);
}
