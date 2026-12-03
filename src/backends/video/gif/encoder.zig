const std = @import("std");
const Allocator = std.mem.Allocator;

pub const Color = packed struct(u24) {
    red: u8,
    green: u8,
    blue: u8,
};

const LogicalScreenDescriptorPackedFields = packed struct(u8) {
    gct_size: u3,
    gct_sorted: bool,
    color_resolution: u3,
    gct: bool,
};

const GraphicControlExtensionPackedFields = packed struct(u8) {
    transparency: bool,
    user_input: bool,
    disposal_method: u3,
    _: u3 = 0,
};

const ImageDescriptorPackedFields = packed struct(u8) {
    size_lct: u3,
    _: u2 = 0,
    sort: bool,
    interlace: bool,
    lct: bool,
};

pub fn Encoder(PixelArray: type, width: comptime_int, height: comptime_int, palette: []const Color) type {
    if (height < 1 or height > std.math.maxInt(u16)) {
        @compileError("Invalid height");
    }
    if (width < 1 or width > std.math.maxInt(u16)) {
        @compileError("Invalid width");
    }

    const gct_size = brk: {
        const len = palette.len;
        if (len < 2 or len > 256 or (len & (len - 1)) != 0) {
            @compileError("Invalid palette size, must be power of 2 between 2 and 256");
        }
        const type_width = @bitSizeOf(@TypeOf(len));
        const base = type_width - @clz(len) - 1;
        break :brk base - 1;
    };

    const ColorIndex = @Int(.unsigned, gct_size + 1);

    const pixel_array_type_info = @typeInfo(PixelArray).array;
    if (ColorIndex != pixel_array_type_info.child) {
        @compileError("Invalid pixel array type");
    }
    if (pixel_array_type_info.len != width * height) {
        @compileError("Invalid pixel array size");
    }

    const Lzw = struct {
        const This = @This();

        const min_code_size = @max(2, gct_size + 1);
        const max_code_size = 12;
        const dictionary_capacity = 1 << max_code_size;
        const clear_code = 1 << min_code_size;
        const eoi_code = clear_code + 1;
        const first_available_code = eoi_code + 1;

        const Code = @Int(.unsigned, max_code_size);
        const CodeCounter = @Int(.unsigned, max_code_size + 1);
        const Width = u4;
        const DictionaryKey = packed struct {
            prefix: Code,
            suffix: ColorIndex,
        };

        bytes: std.ArrayList(u8),
        bytestream_bit_offset: usize,
        dictionary: std.AutoHashMapUnmanaged(DictionaryKey, Code),

        fn init(allocator: Allocator) !This {
            return .{
                .bytes = try .initCapacity(allocator, 1024),
                .bytestream_bit_offset = 0,
                .dictionary = .empty,
            };
        }

        fn deinit(self: *This, allocator: Allocator) void {
            self.bytes.deinit(allocator);
            self.dictionary.deinit(allocator);
        }

        fn reset(self: *This) void {
            self.bytes.clearRetainingCapacity();
            self.bytestream_bit_offset = 0;
            self.dictionary.clearRetainingCapacity();
        }

        fn compress(self: *This, allocator: Allocator, frame: *const PixelArray) !void {
            self.reset();

            var next_available_code: CodeCounter = first_available_code;
            var code_width: Width = min_code_size + 1;

            // begin stream with a clear code
            try self.emit(allocator, clear_code, code_width);

            var prefix_code: Code = frame[0];

            for (frame[1..]) |suffix_index| {
                const dictionary_key = DictionaryKey{
                    .prefix = prefix_code,
                    .suffix = suffix_index,
                };

                if (self.dictionary.get(dictionary_key)) |value| {
                    prefix_code = value;
                    continue;
                }

                try self.emit(allocator, prefix_code, code_width);

                if (next_available_code < dictionary_capacity) {
                    if (code_width < max_code_size and next_available_code == (@as(CodeCounter, 1) << code_width)) {
                        code_width += 1;
                    }

                    try self.dictionary.put(allocator, dictionary_key, @intCast(next_available_code));
                    next_available_code += 1;
                } else {
                    // Dictionary is full, reset it
                    try self.emit(allocator, clear_code, code_width);
                    self.dictionary.clearRetainingCapacity();
                    next_available_code = first_available_code;
                    code_width = min_code_size + 1;
                }

                prefix_code = suffix_index;
            }

            try self.emit(allocator, prefix_code, code_width);

            // decoder may increase its width because it doesn't know we're done
            if (code_width < max_code_size and next_available_code == @as(CodeCounter, 1) << code_width) {
                code_width += 1;
            }

            try self.emit(allocator, eoi_code, code_width);
        }

        fn emit(self: *This, allocator: Allocator, code: Code, code_width: Width) !void {
            const target_len = @divCeil(self.bytestream_bit_offset + code_width, 8);
            const current_len = self.bytes.items.len;
            if (target_len > current_len) {
                try self.bytes.resize(allocator, target_len);
                @memset(self.bytes.items[current_len..], 0); // saves us from padding with zeros at the end
            }

            switch (code_width) {
                inline (min_code_size + 1)...max_code_size => |comptime_width| {
                    const NarrowedCode = @Int(.unsigned, comptime_width);
                    const narrowed_code: NarrowedCode = @intCast(code);
                    std.mem.writePackedInt(NarrowedCode, self.bytes.items, self.bytestream_bit_offset, narrowed_code, .little);
                },
                else => unreachable,
            }

            self.bytestream_bit_offset += code_width;
        }
    };

    const Container = struct {
        const This = @This();

        bytes: std.ArrayList(u8),

        inline fn writeBytes(self: *This, allocator: Allocator, bytes: []const u8) !void {
            return self.bytes.appendSlice(allocator, bytes);
        }

        inline fn writeStr(self: *This, allocator: Allocator, str: []const u8) !void {
            return self.writeBytes(allocator, str);
        }

        fn writeInt(self: *This, allocator: Allocator, T: type, val: T) !void {
            const typeInfo = @typeInfo(T).int;
            if (typeInfo.bits % 8 != 0) {
                @compileError("unsupported integer type: " ++ @typeName(T));
            }

            var buff: [typeInfo.bits / 8]u8 = undefined;
            std.mem.writeInt(T, &buff, val, .little);

            return self.bytes.appendSlice(allocator, &buff);
        }

        fn init(allocator: Allocator) !This {
            return .{
                .bytes = try .initCapacity(allocator, 1024),
            };
        }

        fn deinit(self: *This, allocator: Allocator) void {
            self.bytes.deinit(allocator);
        }

        fn writeHeader(self: *This, allocator: Allocator) !void {
            const packed_fields = LogicalScreenDescriptorPackedFields{
                .gct = true,
                .color_resolution = 0b111,
                .gct_sorted = false,
                .gct_size = gct_size,
            };
            const background = 0;
            const aspect_ratio = 0;

            // header
            try self.writeStr(allocator, "GIF89a");

            // logical screen descriptor
            try self.writeInt(allocator, u16, width);
            try self.writeInt(allocator, u16, height);
            try self.writeInt(allocator, u8, @bitCast(packed_fields));
            try self.writeInt(allocator, u8, background);
            try self.writeInt(allocator, u8, aspect_ratio);

            // global color table
            for (palette) |color| {
                try self.writeInt(allocator, u24, @bitCast(color));
            }

            // application extension block
            try self.writeStr(allocator, "!"); // extension
            try self.writeInt(allocator, u8, 0xFF); // application
            try self.writeInt(allocator, u8, 0x0B); // 11 bytes before actual application data
            try self.writeStr(allocator, "NETSCAPE"); // application identifier
            try self.writeStr(allocator, "2.0"); // application authentication code
            try self.writeInt(allocator, u8, 3); // subblock size in bytes
            try self.writeInt(allocator, u8, 0x01); // subblock identifier
            try self.writeInt(allocator, u16, 0); // loop forever
            try self.writeInt(allocator, u8, 0x00); // terminator
        }

        fn writeFrameHeader(self: *This, allocator: Allocator) !void {
            const gce_packed_fields = GraphicControlExtensionPackedFields{
                .disposal_method = 0,
                .transparency = false,
                .user_input = false,
            };

            const image_packed_fields = ImageDescriptorPackedFields{
                .interlace = false,
                .lct = false,
                .size_lct = 0,
                .sort = false,
            };

            // graphic control extension
            try self.writeStr(allocator, "!"); // extension
            try self.writeInt(allocator, u8, 0xF9); // graphic control
            try self.writeInt(allocator, u8, 4); // 4 bytes of data in the block
            try self.writeInt(allocator, u8, @bitCast(gce_packed_fields));
            try self.writeInt(allocator, u16, 2); // delay for this frame
            try self.writeInt(allocator, u8, 0x00); // transparency index
            try self.writeInt(allocator, u8, 0x00); // terminator

            // image descriptor
            try self.writeStr(allocator, ","); // image descriptor
            try self.writeInt(allocator, u16, 0); // left position
            try self.writeInt(allocator, u16, 0); // top position
            try self.writeInt(allocator, u16, width);
            try self.writeInt(allocator, u16, height);
            try self.writeInt(allocator, u8, @bitCast(image_packed_fields));
        }

        fn writeFrameData(self: *This, allocator: Allocator, frame: Lzw) !void {
            try self.writeInt(allocator, u8, Lzw.min_code_size);

            var remaining = frame.bytes.items.len;
            while (remaining > 0) {
                const length = @min(0xFF, remaining);
                try self.writeInt(allocator, u8, length);

                const offset = frame.bytes.items.len - remaining;
                try self.writeBytes(allocator, frame.bytes.items[offset..][0..length]);
                remaining -= length;
            }

            try self.writeInt(allocator, u8, 0x00);
        }

        fn writeTrailer(self: *This, allocator: Allocator) !void {
            try self.writeStr(allocator, ";");
        }

        fn finalize(self: *This, allocator: Allocator) ![]u8 {
            return self.bytes.toOwnedSlice(allocator);
        }
    };

    return struct {
        pub fn encode(allocator: Allocator, frames: []PixelArray) ![]u8 {
            var container = try Container.init(allocator);
            errdefer container.deinit(allocator);

            try container.writeHeader(allocator);

            var lzw = try Lzw.init(allocator);
            defer lzw.deinit(allocator);

            for (frames) |*frame| {
                try container.writeFrameHeader(allocator);
                try lzw.compress(allocator, frame);
                try container.writeFrameData(allocator, lzw);
            }

            try container.writeTrailer(allocator);

            return container.finalize(allocator);
        }
    };
}
