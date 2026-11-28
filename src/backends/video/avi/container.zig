const std = @import("std");
const Allocator = std.mem.Allocator;

pub const Color = packed struct(u32) {
    blue: u8,
    green: u8,
    red: u8,
    _: u8 = 0,
};

pub fn Container(FrameBuffer: type, width: comptime_int, height: comptime_int, palette: []const Color) type {
    const BufferWrapper = struct {
        const This = @This();

        allocator: Allocator,
        content: std.ArrayList(u8),

        fn init(allocator: Allocator) !This {
            return .{
                .allocator = allocator,
                .content = try std.ArrayList(u8).initCapacity(allocator, 1024),
            };
        }

        fn deinit(self: *This) void {
            self.content.deinit(self.allocator);
        }

        fn write(self: *This, values: anytype) !void {
            inline for (values) |value| {
                const T = @TypeOf(value);
                const typeInfo = @typeInfo(T);
                switch (typeInfo) {
                    .int => |intInfo| {
                        if (intInfo.bits % 8 != 0) {
                            @compileError("unsupported type " ++ @typeName(T));
                        }

                        var buff: [intInfo.bits / 8]u8 = undefined;

                        std.mem.writeInt(T, &buff, value, .little);
                        try self.content.appendSlice(self.allocator, &buff);
                    },
                    .pointer => {
                        const str: []const u8 = value;
                        if (str.len != 4) {
                            @compileError("unsupported type " ++ @typeName(T));
                        }

                        try self.content.appendSlice(self.allocator, value);
                    },
                    else => @compileError("unsupported type " ++ @typeName(T)),
                }
            }
        }

        fn chain(self: *This, other: This) !void {
            const buffer = try other.finalize();
            defer other.allocator.free(buffer);

            try self.content.appendSlice(self.allocator, buffer);
        }

        fn finalize(self: This) ![]u8 {
            var owned = self;

            const size: u32 = @intCast(owned.content.items.len - 8);
            std.mem.writeInt(u32, owned.content.items[4..8], size, .little);
            return owned.content.toOwnedSlice(owned.allocator);
        }
    };

    return struct {
        pub fn makeRiffContainer(frames: []FrameBuffer, allocator: Allocator) ![]u8 {
            var index = try std.ArrayList(struct { usize, usize }).initCapacity(allocator, frames.len);
            defer index.deinit(allocator);

            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{ "RIFF", "SIZE", "AVI " });
            try content.chain(try makeHdrlList(allocator, frames.len));
            try content.chain(try makeMoviList(allocator, frames, &index));
            try content.chain(try makeIndexChunk(allocator, index.items));

            return content.finalize();
        }

        fn makeHdrlList(allocator: Allocator, len_frames: usize) !BufferWrapper {
            const stride: u32 = ((width + 7) / 8) * 4;
            const buffer_size: u32 = stride * height;

            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{ "LIST", "SIZE", "hdrl" });
            try content.chain(try makeAvihChunk(allocator, len_frames, buffer_size));
            try content.chain(try makeStrlList(allocator, len_frames, buffer_size));

            return content;
        }

        fn makeMoviList(allocator: Allocator, frames: []FrameBuffer, index: *std.ArrayList(struct { usize, usize })) !BufferWrapper {
            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{ "LIST", "SIZE", "movi" });

            var current: usize = 4;
            for (frames) |*frame| {
                const frame_chunk = try makeFrameChunk(allocator, frame);

                const size = frame_chunk.content.items.len;
                try index.append(allocator, .{ current, size - 8 });
                current += size;

                try content.chain(frame_chunk);
            }

            return content;
        }

        fn makeStrlList(allocator: Allocator, len_frames: usize, buffer_size: u32) !BufferWrapper {
            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{ "LIST", "SIZE", "strl" });
            try content.chain(try makeStrhChunk(allocator, len_frames, buffer_size));
            try content.chain(try makeStrfChunk(allocator, buffer_size));

            return content;
        }

        fn makeFrameChunk(allocator: Allocator, frame: *const FrameBuffer) !BufferWrapper {
            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{ "00db", "SIZE" });
            try content.content.appendSlice(allocator, frame);

            return content;
        }

        fn makeIndexChunk(allocator: Allocator, indexes: []struct { usize, usize }) !BufferWrapper {
            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{ "idx1", "SIZE" });

            for (indexes) |index| {
                const flags: u32 = 0x00000010;
                const offset, const size = index;

                try content.write(.{ "00db", flags, offset, size });
            }

            return content;
        }

        fn makeAvihChunk(allocator: Allocator, len_frames: usize, buffer_size: u32) !BufferWrapper {
            const cycles_per_frame: u64 = 70_224;
            const clock_frequency: u64 = 1 << 22;

            const frame_period_us: u32 = @intCast((cycles_per_frame * 1_000_000 + clock_frequency / 2) / clock_frequency);

            const bytes_per_second_approx: u32 = @intCast((@as(u64, buffer_size + 8) * clock_frequency + cycles_per_frame - 1) / cycles_per_frame);

            const padding_granularity: u32 = 0;
            const flags: u32 = 0x00000010;
            const total_frames: u32 = @intCast(len_frames);
            const interleaved_file_first_frame: u32 = 0;
            const suggested_buffer_size: u32 = buffer_size;
            const num_streams: u32 = 1;
            const file_width: u32 = width;
            const file_height: u32 = height;
            const reserved: u32 = 0;

            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{
                "avih",
                "SIZE",
                frame_period_us,
                bytes_per_second_approx,
                padding_granularity,
                flags,
                total_frames,
                interleaved_file_first_frame,
                num_streams,
                suggested_buffer_size,
                file_width,
                file_height,
                reserved,
                reserved,
                reserved,
                reserved,
            });

            return content;
        }

        fn makeStrhChunk(allocator: Allocator, len_frames: usize, buffer_size: u32) !BufferWrapper {
            const flags: u32 = 0x00000000;
            const priority: u16 = 0;
            const language: u16 = 0;
            const initial_frames: u32 = 0;
            const scale: u32 = 70_224; // dots per frame
            const rate: u32 = 1 << 22; // clock frequency
            const start: u32 = 0;
            const length: u32 = @intCast(len_frames);
            const suggested_buffer_size: u32 = buffer_size;
            const quality: u32 = @bitCast(@as(i32, -1));
            const sample_size: u32 = 0;
            const frame_left: i16 = 0;
            const frame_top: i16 = 0;
            const frame_right: i16 = width;
            const frame_bottom: i16 = height;

            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{
                "strh",
                "SIZE",
                "vids",
                "DIB ",
                flags,
                priority,
                language,
                initial_frames,
                scale,
                rate,
                start,
                length,
                suggested_buffer_size,
                quality,
                sample_size,
                frame_left,
                frame_top,
                frame_right,
                frame_bottom,
            });

            return content;
        }

        fn makeStrfChunk(allocator: Allocator, buffer_size: u32) !BufferWrapper {
            const size: u32 = 40; // the size of this struct, including the size field itself, even though the struct is constant size (does NOT include array at the end) (???)
            const bitmap_width: i32 = width;
            const bitmap_height: i32 = -height;
            const planes: u16 = 1;
            const bit_count: u16 = 4;
            const compression: u32 = 0;
            const image_size: u32 = buffer_size;
            const x_pels_per_meter: i32 = 0;
            const y_pels_per_meter: i32 = 0;
            const clr_used: u32 = 4;
            const clr_important: u32 = 0;

            if (clr_used != palette.len) {
                @compileError("only len=4 palettes supported");
            }

            var content = try BufferWrapper.init(allocator);
            errdefer content.deinit();

            try content.write(.{
                "strf",
                "SIZE",
                size,
                bitmap_width,
                bitmap_height,
                planes,
                bit_count,
                compression,
                image_size,
                x_pels_per_meter,
                y_pels_per_meter,
                clr_used,
                clr_important,
                @as(u32, @bitCast(palette[0])), // see assertion above about only len=4 supported
                @as(u32, @bitCast(palette[1])),
                @as(u32, @bitCast(palette[2])),
                @as(u32, @bitCast(palette[3])),
            });

            return content;
        }
    };
}
