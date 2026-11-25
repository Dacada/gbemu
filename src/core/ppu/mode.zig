const std = @import("std");

const types = @import("types.zig");
const ObjectAttrs = types.ObjectAttrs;
const Pixel = types.Pixel;
const FetcherType = types.FetcherType;
const ModeData = @import("ModeData.zig");
const ScannedOamEntry = @import("ScannedOamEntry.zig");

const Fetcher = @import("fetcher.zig").Fetcher;
const Fifo = @import("Fifo.zig");

const PpuInterface = @import("PpuInterface.zig");

const mmio_register = @import("../utils/mmio_register.zig");
const STAT = mmio_register.STAT;
const LCDC = mmio_register.LCDC;

const Mode0 = struct {
    const This = @This();

    fn init() This {
        return .{};
    }

    fn tick(_: *This, data: *ModeData, _: PpuInterface) ?ModeUnion {
        if (data.scanline_duration == 455) {
            data.scanline_duration = 0;
            if (data.ly == 143) {
                data.ly += 1; // we do keep increasing ly in vblank
                data.window_line_counter = 0; // reset this mode3 register when entering vblank
                return .{ .Mode1 = .init() };
            } else {
                data.ly += 1;
                return .{ .Mode2 = .init() };
            }
        } else {
            data.scanline_duration += 1;
            return null;
        }
    }
};

const Mode1 = struct {
    const This = @This();

    fn init() This {
        return .{};
    }

    fn tick(_: *This, data: *ModeData, _: PpuInterface) ?ModeUnion {
        if (data.scanline_duration == 455) {
            data.scanline_duration = 0;
            if (data.ly == 153) {
                data.ly = 0;
                data.wy_eq_ly = false;
                return .{
                    .Mode2 = .init(),
                };
            } else {
                data.ly += 1;
                return null;
            }
        } else {
            data.scanline_duration += 1;
            return null;
        }
    }
};

const Mode2 = struct {
    const This = @This();

    objs_idx: u8,
    oam_addr: u8,
    current: struct { x: u8, y: u8 },
    state: enum { read_next, write_next },

    fn init() This {
        return .{
            .objs_idx = 0,
            .oam_addr = 0,
            .current = .{
                .x = 0,
                .y = 0,
            },
            .state = .read_next,
        };
    }

    fn tick(self: *This, data: *ModeData, ppu: PpuInterface) ?ModeUnion {
        data.scanline_duration += 1;

        switch (self.state) {
            .read_next => {
                self.current.y, self.current.x = ppu.readOam(self.oam_addr);
                self.state = .write_next;
            },
            .write_next => {
                // object's y coordinate is offset by 16 from the actual screen coordinate
                const line = data.ly + 16;
                const height = ppu.obj_size.height();
                if (self.objs_idx < 10 and line >= self.current.y and line < @as(u16, self.current.y) + height) {
                    const entry: ScannedOamEntry = .{
                        .x = self.current.x,
                        .y = self.current.y,
                        .addr = self.oam_addr,
                    };

                    // stable insertion sort by x position
                    var pos = self.objs_idx;
                    while (pos > 0 and data.objects_for_this_scanline[pos - 1].x > entry.x) {
                        data.objects_for_this_scanline[pos] = data.objects_for_this_scanline[pos - 1];
                        pos -= 1;
                    }

                    data.objects_for_this_scanline[pos] = entry;
                    data.objects_fetched_this_scanline[self.objs_idx] = false;
                    self.objs_idx += 1;
                    data.total_objects_for_this_scanline = self.objs_idx;
                }

                self.oam_addr += 4;
                self.state = .read_next;
            },
        }

        if (self.oam_addr >= 4 * 40) {
            return .{
                .Mode3 = .init(),
            };
        }
        return null;
    }
};

fn Mode3Generic(c_Fetcher: fn (FetcherType) type, c_Fifo: type) type {
    return struct {
        const This = @This();

        bg_win_fetcher: c_Fetcher(.win_bg),
        obj_fetcher: c_Fetcher(.obj),
        active_fetcher: FetcherType,

        bg_win_fifo: c_Fifo,
        obj_fifo: c_Fifo,

        x: u8,
        had_window: bool,
        pixels_to_discard: ?u8,
        discarded_pixels: u8,

        fn init() This {
            return .{
                .bg_win_fetcher = .init(),
                .obj_fetcher = .init(),
                .active_fetcher = .win_bg,

                .bg_win_fifo = .init(),
                .obj_fifo = .init(),

                .x = 0,
                .had_window = false,
                .pixels_to_discard = null,
                .discarded_pixels = 0,
            };
        }

        fn tick(self: *This, data: *ModeData, ppu: PpuInterface) ?ModeUnion {
            data.scanline_duration += 1;

            if (self.pixels_to_discard == null) {
                self.pixels_to_discard = ppu.bg_viewport.x % 8;
            }

            self.setActiveFetcher(data);
            switch (self.active_fetcher) {
                .win_bg => self.bg_win_fetcher.tick(ppu, &self.bg_win_fifo),
                .obj => self.obj_fetcher.tick(ppu, &self.obj_fifo),
            }
            self.setActiveFetcher(data);

            if (self.active_fetcher != .obj) {
                const pixel = self.renderPixel(ppu);
                if (pixel) |p| {
                    if (self.discarded_pixels < self.pixels_to_discard.?) {
                        self.discarded_pixels += 1;
                    } else {
                        ppu.submitPixel(p);
                        self.x += 1;
                    }
                }
            }

            if (self.x >= 160) {
                if (self.had_window) {
                    data.window_line_counter += 1;
                }
                return .{
                    .Mode0 = .init(),
                };
            }

            if (self.shouldBeInWinMode(data, ppu)) {
                self.bg_win_fetcher.switchToWinMode(&self.bg_win_fifo);
                self.had_window = true;
            }

            return null;
        }

        fn shouldBeInWinMode(self: This, data: *ModeData, ppu: PpuInterface) bool {
            if (!ppu.bg_window_enable) {
                return false;
            }
            if (!ppu.window_enable) {
                return false;
            }
            if (!data.wy_eq_ly) {
                return false;
            }
            if (self.x + 7 < ppu.win_viewport.x) {
                return false;
            }
            return true;
        }

        fn setActiveFetcher(self: *This, data: *const ModeData) void {
            if (self.shouldFetchObject(data)) |idx| {
                self.active_fetcher = .obj;
                self.obj_fetcher.obj_idx = idx;
            } else {
                self.active_fetcher = .win_bg;
            }
        }

        fn shouldFetchObject(self: *This, data: *const ModeData) ?u8 {
            for (0..data.total_objects_for_this_scanline) |i| {
                if (data.objects_for_this_scanline[i].x <= self.x + 8 and
                    !data.objects_fetched_this_scanline[i])
                {
                    return @intCast(i);
                }
            }
            return null;
        }

        fn renderPixel(self: *This, ppu: PpuInterface) ?u2 {
            const pixel, const which = self.resolvePixel(ppu) orelse return null;

            const palette = switch (which) {
                .bg_win => ppu.bg_win_palette,
                .obj => switch (pixel.palette) {
                    .obp0 => ppu.obj_palette_1,
                    .obp1 => ppu.obj_palette_2,
                },
            };

            return @backingInt(palette[pixel.color_idx]);
        }

        fn resolvePixel(self: *This, ppu: PpuInterface) ?struct { Pixel, enum { bg_win, obj } } {
            if (self.bg_win_fifo.empty()) {
                return null;
            }

            var bg_win_pixel = self.bg_win_fifo.pop();

            if (!ppu.bg_window_enable) {
                bg_win_pixel.color_idx = 0;
            }

            if (self.obj_fifo.empty()) {
                return .{ bg_win_pixel, .bg_win };
            }

            const obj_pixel = self.obj_fifo.pop();

            if (obj_pixel.color_idx == 0) {
                return .{ bg_win_pixel, .bg_win };
            }

            if (obj_pixel.priority == .bg_window_drawn_over and bg_win_pixel.color_idx != 0) {
                return .{ bg_win_pixel, .bg_win };
            }

            return .{ obj_pixel, .obj };
        }
    };
}

const Mode3 = Mode3Generic(Fetcher, Fifo);

const ModeUnion = union(STAT.PPUMode) {
    Mode0: Mode0,
    Mode1: Mode1,
    Mode2: Mode2,
    Mode3: Mode3,
};

pub fn Mode(Ppu: type) type {
    return struct {
        const This = @This();

        inner: ModeUnion,
        data: ModeData,

        pub fn init() This {
            return .{
                .inner = .{ .Mode0 = .init() },
                .data = .{},
            };
        }

        pub fn tick(self: *This, ppu: *const Ppu) void {
            if (self.data.ly == ppu.win_viewport.y.resolve(null)) {
                self.data.wy_eq_ly = true;
            }

            const next = switch (self.inner) {
                inline else => |*mode| mode.tick(&self.data, PpuInterface.init(ppu)),
            };

            if (next) |new_mode| {
                self.inner = new_mode;
            }
        }

        pub fn reset(self: *This) void {
            self.* = .init();
        }

        pub fn tag(self: This) STAT.PPUMode {
            return std.meta.activeTag(self.inner);
        }
    };
}
