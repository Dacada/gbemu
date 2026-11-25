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

        pixels: if (which == .win_bg) [8]Pixel else void,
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

                .pixels = if (which == .win_bg) @splat(@bitCast(@as(u4, 0))) else {},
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

        pub fn tick(self: *This, ppu: PpuInterface, fifo: *Fifo) void {
            self.fifo = fifo;

            inline for (@typeInfo(State).@"enum".field_names) |state| {
                if (self.state == @field(State, state)) {
                    if (which == .obj) {
                        const name = "tick_objects_" ++ state;
                        if (@hasDecl(This, name)) {
                            self.state = @field(This, name)(self, ppu);
                            return;
                        }
                    } else {
                        inline for (@typeInfo(FetchMode).@"enum".field_names) |mode| {
                            if (self.mode == @field(FetchMode, mode)) {
                                const name = "tick_" ++ mode ++ "_" ++ state;
                                if (@hasDecl(This, name)) {
                                    self.state = @field(This, name)(self, ppu);
                                    return;
                                }
                            }
                        }
                    }

                    const name = "tick_" ++ state;
                    if (@hasDecl(This, name)) {
                        self.state = @field(This, name)(self, ppu);
                        return;
                    } else {
                        @panic("missing comptime definitions");
                    }
                }
            }
        }

        fn tick_background_fetch_tile_1(self: *This, ppu: PpuInterface) State {
            const base_addr: u16 = ppu.bg_tile_map_area.resolve(null).baseAddr();
            const x_offset = self.xpos +% @as(u5, @intCast(ppu.bg_viewport.x.resolve(null) / 8));
            const y_offset = 32 * (ppu.ly +% @as(u5, @intCast(ppu.bg_viewport.y.resolve(null) / 8)));
            self.addr = base_addr + x_offset + y_offset;
            return .fetch_tile_2;
        }

        fn tick_window_fetch_tile_1(self: *This, ppu: PpuInterface) State {
            const base_addr: u16 = ppu.window_tile_map_area.resolve(null).baseAddr();
            const x_offset = self.xpos;
            const y_offset = 32 * ((ppu.window_line_counter / 8) & 0x1F);
            self.addr = base_addr + x_offset + y_offset;
            return .fetch_tile_2;
        }

        fn tick_objects_fetch_tile_1(self: *This, data: *const ModeData) State {
            self.addr = data.objects_for_this_scanline[self.obj_idx].addr + 2;
            return .fetch_tile_2;
        }

        fn tick_objects_fetch_tile_2(self: *This, ppu: PpuInterface) State {
            self.tilenum, const attrs = ppu.mmu.read_oam(self.addr);
            self.attrs = @bitCast(attrs);
            return .fetch_data_low_1;
        }

        fn tick_fetch_tile_2(self: *This, ppu: PpuInterface) State {
            self.tilenum = ppu.mmu.read_vram(ppu, self.addr);
            return .fetch_data_low_1;
        }

        fn tick_objects_fetch_data_low_1(self: *This, ppu: PpuInterface) State {
            const height_enum = ppu.obj_size.resolve(null);
            const height = height_enum.height();

            const tilenum = if (height_enum == .size_8x16)
                self.tilenum & 0xFE
            else
                self.tilenum;
            const tile_offset = @as(u16, tilenum) * 16;

            var row = ppu.ly + 16 - ppu.objects_for_this_scanline[self.obj_idx].y;
            if (self.attrs.yflip == .flipped) {
                row = height - 1 - row;
            }

            self.addr = tile_offset + row * 2;

            return .fetch_data_low_2;
        }

        fn tick_fetch_data_low_1(self: *This, ppu: PpuInterface) State {
            const tile_offset_method: LCDC.TileDataMethod = ppu.bg_window_tile_data_area.resolve(null);

            const tile_offset: u16 = switch (tile_offset_method) {
                .method_8000 => @as(u16, self.tilenum) * 16,
                .method_8800 => blk: {
                    const signed_tile: i8 = @bitCast(self.tilenum);
                    const offset: i16 = 0x1000 + @as(i16, signed_tile) * 16;
                    break :blk @intCast(offset);
                },
            };

            const row: u16 = switch (self.mode) {
                .background => (@as(u16, ppu.ly) + ppu.bg_viewport.y.resolve(null)) & 7,
                .window => ppu.window_line_counter & 7,
            };

            self.addr = tile_offset + row * 2;

            return .fetch_data_low_2;
        }

        fn tick_fetch_data_low_2(self: *This, ppu: PpuInterface) State {
            self.data_low = ppu.mmu.read_vram(ppu, self.addr);
            return .fetch_data_high_1;
        }

        fn tick_fetch_data_high_1(self: *This, _: PpuInterface) State {
            self.addr += 1;
            return .fetch_data_high_2;
        }

        fn tick_fetch_data_high_2(self: *This, ppu: PpuInterface) State {
            self.data_high = ppu.mmu.read_vram(ppu, self.addr);

            if (which == .win_bg and self.virgin) {
                self.virgin = false;
                return .fetch_tile_1;
            }

            return self.attemptImmediatePush();
        }

        fn attemptImmediatePush(self: *This, ppu: PpuInterface) State {
            if (which == .obj) {
                self.pushObjects(ppu);
                return .fetch_tile_1;
            } else {
                self.pixels = self.calculatePixels();
                return self.tick_push(ppu);
            }
        }

        fn pushObjects(self: *This, ppu: PpuInterface) void {
            const pixels = self.calculatePixels();
            const objx = ppu.objects_for_this_scanline[self.obj_idx].x;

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

            ppu.objects_fetched_this_scanline[self.obj_idx] = true;
        }

        fn mergePixels(curr: Pixel, next: Pixel) Pixel {
            if (curr.color_idx == 0) {
                return next;
            }
            return curr;
        }

        fn tick_push(self: *This, _: PpuInterface) State {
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
                const bit = if (which == .obj and self.attrs.xflip == .flipped) i else (7 - i);

                const color_idx_low: u1 = (self.data_low & 1 << bit) >> bit;
                const color_idx_high: u1 = (self.data_high & 1 << bit) >> bit;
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
