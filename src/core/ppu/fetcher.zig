const Fifo = @import("Fifo.zig");

const types = @import("types.zig");
const Pixel = types.Pixel;
const ObjectAttrs = types.ObjectAttrs;
const FetcherType = types.FetcherType;

const ModeData = @import("ModeData.zig");
const PpuInterface = @import("PpuInterface.zig");

const LCDC = @import("../utils/mmio_register.zig").LCDC;

pub fn Fetcher(which: FetcherType) type {
    return struct {
        const This = @This();

        const State = enum {
            fetch_tile_1,
            fetch_tile_2,
            fetch_data_low_1,
            fetch_data_low_2,
            fetch_data_high_1,
            fetch_data_high_2,
            push,
        };

        const FetchMode = enum {
            background,
            window,
        };

        fifo: *Fifo,

        state: State,
        mode: if (which == .win_bg) FetchMode else void,

        xpos: u5,
        addr: u16,
        tilenum: u8,
        data_high: u8,
        data_low: u8,

        pixels: [8]Pixel,

        attrs: if (which == .obj) ObjectAttrs else void,
        virgin: if (which == .win_bg) bool else void,
        obj_idx: if (which == .obj) u8 else void,

        pub fn init() This {
            return .{
                .fifo = undefined,

                .state = .fetch_tile_1,
                .mode = if (which == .win_bg) .background else {},

                .xpos = 0,
                .addr = 0,
                .tilenum = 0,
                .data_high = 0,
                .data_low = 0,

                .pixels = @splat(@bitCast(@as(u4, 0))),

                .attrs = if (which == .obj) @bitCast(@as(u8, 0)) else {},
                .virgin = if (which == .win_bg) true else {},
                .obj_idx = if (which == .obj) 0 else {},
            };
        }

        pub fn switchToWinMode(self: *This, fifo: *Fifo) void {
            if (self.mode == .window) {
                return;
            }

            self.state = .fetch_tile_1;
            self.mode = .window;
            self.xpos = 0;
            fifo.reset();
        }

        pub fn tick(self: *This, ppu: PpuInterface, data: *ModeData, fifo: *Fifo) void {
            self.fifo = fifo;

            inline for (@typeInfo(State).@"enum".field_names) |state| {
                if (self.state == @field(State, state)) {
                    if (which == .obj) {
                        const name = "tick_objects_" ++ state;
                        if (@hasDecl(This, name)) {
                            self.state = @field(This, name)(self, ppu, data);
                            return;
                        }
                    } else {
                        inline for (@typeInfo(FetchMode).@"enum".field_names) |mode| {
                            if (self.mode == @field(FetchMode, mode)) {
                                const name = "tick_" ++ mode ++ "_" ++ state;
                                if (@hasDecl(This, name)) {
                                    self.state = @field(This, name)(self, ppu, data);
                                    return;
                                }
                            }
                        }
                    }

                    const name = "tick_" ++ state;
                    if (@hasDecl(This, name)) {
                        self.state = @field(This, name)(self, ppu, data);
                        return;
                    } else {
                        @panic("missing comptime definitions");
                    }
                }
            }
        }

        pub fn tick_background_fetch_tile_1(self: *This, ppu: PpuInterface, data: *ModeData) State {
            const base_addr: u16 = ppu.bg_tile_map_area.baseAddr();

            const x_offset: u16 = self.xpos +% @as(u5, @intCast(ppu.bg_viewport.x / 8));

            const bg_y: u8 = data.ly +% ppu.bg_viewport.y;
            const y_offset = 32 * @as(u16, bg_y / 8);

            self.addr = base_addr + x_offset + y_offset;
            return .fetch_tile_2;
        }

        pub fn tick_window_fetch_tile_1(self: *This, ppu: PpuInterface, data: *ModeData) State {
            const base_addr: u16 = ppu.win_tile_map_area.baseAddr();

            const x_offset = self.xpos;

            const y_offset = 32 * @as(u16, ((data.window_line_counter / 8) & 0x1F));

            self.addr = base_addr + x_offset + y_offset;
            return .fetch_tile_2;
        }

        pub fn tick_objects_fetch_tile_1(self: *This, _: PpuInterface, data: *ModeData) State {
            self.addr = data.objects_for_this_scanline[self.obj_idx].addr + 2;
            return .fetch_tile_2;
        }

        pub fn tick_objects_fetch_tile_2(self: *This, ppu: PpuInterface, _: *ModeData) State {
            self.tilenum, const attrs = ppu.readOam(@intCast(self.addr));
            self.attrs = @bitCast(attrs);
            return .fetch_data_low_1;
        }

        pub fn tick_fetch_tile_2(self: *This, ppu: PpuInterface, _: *ModeData) State {
            self.tilenum = ppu.readVram(self.addr);
            return .fetch_data_low_1;
        }

        pub fn tick_objects_fetch_data_low_1(self: *This, ppu: PpuInterface, data: *ModeData) State {
            const height_enum = ppu.obj_size;
            const height = height_enum.height();

            const tilenum = if (height_enum == .size_8x16)
                self.tilenum & 0xFE
            else
                self.tilenum;
            const tile_offset = @as(u16, tilenum) * 16;

            var row = data.ly + 16 - data.objects_for_this_scanline[self.obj_idx].y;
            if (self.attrs.yflip == .flipped) {
                row = height - 1 - row;
            }

            self.addr = tile_offset + row * 2;

            return .fetch_data_low_2;
        }

        pub fn tick_fetch_data_low_1(self: *This, ppu: PpuInterface, data: *ModeData) State {
            const tile_offset_method: LCDC.TileDataMethod = ppu.bg_win_tile_data_area;

            const tile_offset: u16 = switch (tile_offset_method) {
                .method_8000 => @as(u16, self.tilenum) * 16,
                .method_8800 => blk: {
                    const signed_tile: i8 = @bitCast(self.tilenum);
                    const offset: i16 = 0x1000 + @as(i16, signed_tile) * 16;
                    break :blk @intCast(offset);
                },
            };

            const row: u16 = switch (self.mode) {
                .background => (@as(u16, data.ly) + ppu.bg_viewport.y) & 7,
                .window => data.window_line_counter & 7,
            };

            self.addr = tile_offset + row * 2;

            return .fetch_data_low_2;
        }

        pub fn tick_fetch_data_low_2(self: *This, ppu: PpuInterface, _: *ModeData) State {
            self.data_low = ppu.readVram(self.addr);
            return .fetch_data_high_1;
        }

        pub fn tick_fetch_data_high_1(self: *This, _: PpuInterface, _: *ModeData) State {
            self.addr += 1;
            return .fetch_data_high_2;
        }

        pub fn tick_fetch_data_high_2(self: *This, ppu: PpuInterface, data: *ModeData) State {
            self.data_high = ppu.readVram(self.addr);

            if (which == .win_bg and self.virgin) {
                self.virgin = false;
                return .fetch_tile_1;
            }

            return self.attemptImmediatePush(ppu, data);
        }

        fn attemptImmediatePush(self: *This, ppu: PpuInterface, data: *ModeData) State {
            if (which == .obj) {
                self.pushObjects(data);
                return .fetch_tile_1;
            } else {
                self.pixels = self.calculatePixels();
                return self.tick_push(ppu, data);
            }
        }

        fn pushObjects(self: *This, data: *ModeData) void {
            const pixels = self.calculatePixels();
            const objx = data.objects_for_this_scanline[self.obj_idx].x;

            const shifted = if (objx < 8)
                pixels[8 - objx ..]
            else
                &pixels;

            var counter: u8 = 0;
            while (counter < self.fifo.size() and counter < shifted.len) {
                const pix = self.fifo.at(counter);
                pix.* = mergePixels(pix.*, shifted[counter]);
                counter += 1;
            }

            for (shifted[counter..]) |pixel| {
                self.fifo.push(pixel);
            }

            data.objects_fetched_this_scanline[self.obj_idx] = true;
        }

        fn mergePixels(curr: Pixel, next: Pixel) Pixel {
            if (curr.color_idx == 0) {
                return next;
            }
            return curr;
        }

        pub fn tick_push(self: *This, _: PpuInterface, _: *ModeData) State {
            if (!self.fifo.empty()) {
                return .push;
            }

            for (self.pixels) |pixel| {
                self.fifo.push(pixel);
            }
            self.xpos +%= 1;

            return .fetch_tile_1;
        }

        fn calculatePixels(self: *This) [8]Pixel {
            var pixels: [8]Pixel = undefined;
            for (0..8) |i| {
                const bit: u3 = @intCast(if (which == .obj and self.attrs.xflip == .flipped) i else (7 - i));

                const color_idx_low: u1 = @intCast((self.data_low & @as(u8, 1) << bit) >> bit);
                const color_idx_high: u1 = @intCast((self.data_high & @as(u8, 1) << bit) >> bit);
                const color_idx: u2 = (@as(u2, color_idx_high) << 1) | color_idx_low;

                pixels[i] = .{
                    .color_idx = color_idx,
                    .palette = if (which == .obj) self.attrs.palette else .obp0,
                    .priority = if (which == .obj) self.attrs.priority else .none,
                };
            }
            return pixels;
        }
    };
}
