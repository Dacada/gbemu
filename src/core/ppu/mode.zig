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

const TestPpu = struct {
    const BGP = mmio_register.BGP;

    pub const Mmu = struct {
        oam_addr: u8 = 0,
        oam_val: struct { u8, u8 } = .{ 0, 0 },
        oam_count: usize = 0,

        vram_addr: u16 = 0,
        vram_val: u8 = 0,
        vram_count: usize = 0,

        pub fn readOam(self: *@This(), addr: u8) struct { u8, u8 } {
            self.oam_count += 1;
            self.oam_addr = addr;
            return self.oam_val;
        }

        pub fn readVram(self: *@This(), addr: u16) u8 {
            self.vram_count += 1;
            self.vram_addr = addr;
            return self.vram_val;
        }
    };

    pub const VideoBackend = struct {
        pixel: u2 = 0,

        pub fn submit(self: *@This(), value: u2) void {
            self.pixel = value;
        }
    };

    fn MockTrackedValue(T: type) type {
        return struct {
            val: T,

            fn init(val: T) @This() {
                return .{
                    .val = val,
                };
            }

            fn set(self: *@This(), val: T) void {
                self.val = val;
            }

            pub fn resolve(self: @This(), _: anytype) T {
                return self.val;
            }
        };
    }

    mmu: *Mmu,
    video_backend: *VideoBackend,

    obj_size: MockTrackedValue(LCDC.ObjSize),

    bg_win_enable: MockTrackedValue(bool),
    win_enable: MockTrackedValue(bool),

    bg_win_tile_data_area: MockTrackedValue(LCDC.TileDataMethod),

    bg_tile_map_area: MockTrackedValue(LCDC.TileMapArea),
    win_tile_map_area: MockTrackedValue(LCDC.TileMapArea),

    bg_viewport: struct {
        x: MockTrackedValue(u8),
        y: MockTrackedValue(u8),
    },
    win_viewport: struct {
        x: MockTrackedValue(u8),
        y: MockTrackedValue(u8),
    },

    bg_win_palette: [4]MockTrackedValue(BGP.Color),
    obj_palette_1: [4]MockTrackedValue(BGP.Color),
    obj_palette_2: [4]MockTrackedValue(BGP.Color),

    fn init(mmu: *Mmu, vid: *VideoBackend) @This() {
        return .{
            .mmu = mmu,
            .video_backend = vid,

            .obj_size = .init(.size_8x8),

            .bg_win_enable = .init(false),
            .win_enable = .init(false),

            .bg_win_tile_data_area = .init(.method_8800),

            .bg_tile_map_area = .init(.addr_9800_to_9BFF),
            .win_tile_map_area = .init(.addr_9800_to_9BFF),

            .bg_viewport = .{
                .x = .init(0),
                .y = .init(0),
            },
            .win_viewport = .{
                .x = .init(0),
                .y = .init(0),
            },

            .bg_win_palette = .{
                .init(.white),
                .init(.white),
                .init(.white),
                .init(.white),
            },
            .obj_palette_1 = .{
                .init(.white),
                .init(.white),
                .init(.white),
                .init(.white),
            },
            .obj_palette_2 = .{
                .init(.white),
                .init(.white),
                .init(.white),
                .init(.white),
            },
        };
    }
};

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

    test "counters" {
        var data = ModeData{};
        var mode0 = Mode0.init();

        data.ly = 0;
        data.scanline_duration = 0;

        data.window_line_counter = 0xFF;

        for (0..144) |j| {
            for (0..455) |i| {
                try std.testing.expectEqual(i, data.scanline_duration);
                const res = mode0.tick(&data, undefined);
                try std.testing.expectEqual(null, res);
                try std.testing.expectEqual(i + 1, data.scanline_duration);
                try std.testing.expectEqual(0xFF, data.window_line_counter);
            }
            try std.testing.expectEqual(j, data.ly);
            if (j != 143) {
                const res = mode0.tick(&data, undefined);
                try std.testing.expectEqual(0, data.scanline_duration);
                try std.testing.expect(res != null);
                try std.testing.expectEqual(.Mode2, std.meta.activeTag(res.?));
                try std.testing.expectEqual(0xFF, data.window_line_counter);
            } else {
                const res = mode0.tick(&data, undefined);
                try std.testing.expectEqual(0, data.scanline_duration);
                try std.testing.expectEqual(0, data.window_line_counter);
                try std.testing.expect(res != null);
                try std.testing.expectEqual(.Mode1, std.meta.activeTag(res.?));
            }
            try std.testing.expectEqual(j + 1, data.ly);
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

    test "counters" {
        var data = ModeData{};
        var mode1 = Mode1.init();

        data.ly = 0;
        data.scanline_duration = 0;

        data.wy_eq_ly = true;

        for (0..154) |j| {
            for (0..455) |i| {
                try std.testing.expectEqual(i, data.scanline_duration);
                const res = mode1.tick(&data, undefined);
                try std.testing.expectEqual(null, res);
                try std.testing.expectEqual(i + 1, data.scanline_duration);
                try std.testing.expect(data.wy_eq_ly);
            }
            try std.testing.expectEqual(j, data.ly);
            if (j != 153) {
                const res = mode1.tick(&data, undefined);
                try std.testing.expectEqual(0, data.scanline_duration);
                try std.testing.expectEqual(null, res);
                try std.testing.expectEqual(j + 1, data.ly);
                try std.testing.expect(data.wy_eq_ly);
            } else {
                const res = mode1.tick(&data, undefined);
                try std.testing.expectEqual(0, data.scanline_duration);
                try std.testing.expect(!data.wy_eq_ly);
                try std.testing.expect(res != null);
                try std.testing.expectEqual(.Mode2, std.meta.activeTag(res.?));
                try std.testing.expectEqual(0, data.ly);
            }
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
                }

                data.total_objects_for_this_scanline = self.objs_idx;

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

const Mode2TestOam = [40][2]u8;

fn emptyTestOam() Mode2TestOam {
    return @splat(.{ 0, 0 });
}

fn runMode2Test(
    data: *ModeData,
    oam: *const Mode2TestOam,
    large_objects: bool,
) !void {
    var mmu = TestPpu.Mmu{};
    var vid = TestPpu.VideoBackend{};
    var ppu = TestPpu.init(&mmu, &vid);
    const ppu_ptr: *const TestPpu = &ppu;

    ppu.obj_size.set(
        if (large_objects) .size_8x16 else .size_8x8,
    );

    var mode2 = Mode2.init();

    const initial_duration = data.scanline_duration;
    const initial_ly = data.ly;
    const initial_window_line_counter = data.window_line_counter;
    const initial_wy_eq_ly = data.wy_eq_ly;

    const initial_read_count = ppu.mmu.oam_count;

    for (oam, 0..) |entry, i| {
        ppu.mmu.oam_val = .{ entry[0], entry[1] };

        for (0..2) |dot| {
            const result = mode2.tick(
                data,
                PpuInterface.init(ppu_ptr),
            );

            const elapsed = i * 2 + dot + 1;

            try std.testing.expectEqual(
                initial_duration + @as(u16, @intCast(elapsed)),
                data.scanline_duration,
            );

            if (elapsed == 80) {
                try std.testing.expect(result != null);
                try std.testing.expectEqual(
                    .Mode3,
                    std.meta.activeTag(result.?),
                );
            } else {
                try std.testing.expect(result == null);
            }
        }

        try std.testing.expectEqual(
            initial_read_count + i + 1,
            ppu.mmu.oam_count,
        );

        try std.testing.expectEqual(
            @as(u8, @intCast(i * 4)),
            ppu.mmu.oam_addr,
        );
    }

    try std.testing.expectEqual(initial_ly, data.ly);

    try std.testing.expectEqual(
        initial_window_line_counter,
        data.window_line_counter,
    );

    try std.testing.expectEqual(
        initial_wy_eq_ly,
        data.wy_eq_ly,
    );

    try std.testing.expect(
        data.total_objects_for_this_scanline <= 10,
    );

    for (data.objects_fetched_this_scanline[0..data.total_objects_for_this_scanline]) |fetched| {
        try std.testing.expect(!fetched);
    }
}

fn expectMode2Objects(
    data: *const ModeData,
    expected: []const ScannedOamEntry,
) !void {
    try std.testing.expectEqual(
        expected.len,
        @as(usize, data.total_objects_for_this_scanline),
    );

    for (expected, 0..) |entry, i| {
        try std.testing.expectEqual(
            entry,
            data.objects_for_this_scanline[i],
        );
    }
}

test "Mode2: empty OAM scan" {
    var data = ModeData{};
    const oam = emptyTestOam();

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &.{});
}

test "Mode2: empty OAM scan with 8x16 objects" {
    var data = ModeData{};
    const oam = emptyTestOam();

    try runMode2Test(&data, &oam, true);
    try expectMode2Objects(&data, &.{});
}

test "Mode2: nonzero initial scanline duration" {
    var data = ModeData{
        .scanline_duration = 4,
    };

    const oam = emptyTestOam();

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &.{});

    try std.testing.expectEqual(
        @as(u16, 84),
        data.scanline_duration,
    );
}

test "Mode2: exhaustive vertical eligibility" {
    for ([_]bool{ false, true }) |large_objects| {
        const height: i16 = if (large_objects) 16 else 8;

        for (0..144) |ly| {
            for (0..256) |y| {
                var data = ModeData{
                    .ly = @intCast(ly),
                };

                var oam = emptyTestOam();

                oam[0] = .{ @intCast(y), 8 };

                const top = @as(i16, @intCast(y)) - 16;
                const bottom = top + height;
                const line: i16 = @intCast(ly);

                const eligible =
                    line >= top and line < bottom;

                errdefer std.debug.print(
                    "\nLY={d}, Y={d}, height={d}, eligible={}\n",
                    .{ ly, y, height, eligible },
                );

                try runMode2Test(
                    &data,
                    &oam,
                    large_objects,
                );

                if (eligible) {
                    try expectMode2Objects(&data, &.{
                        .{
                            .x = 8,
                            .y = @intCast(y),
                            .addr = 0,
                        },
                    });
                } else {
                    try expectMode2Objects(&data, &.{});
                }
            }
        }
    }
}

test "Mode2: horizontal position does not affect eligibility" {
    for (0..256) |x| {
        var data = ModeData{};
        var oam = emptyTestOam();

        oam[0] = .{ 16, @intCast(x) };

        errdefer std.debug.print(
            "\nX={d}\n",
            .{x},
        );

        try runMode2Test(&data, &oam, false);

        try expectMode2Objects(&data, &.{
            .{
                .x = @intCast(x),
                .y = 16,
                .addr = 0,
            },
        });
    }
}

test "Mode2: every OAM entry can be selected" {
    for (0..40) |i| {
        var data = ModeData{
            .ly = 40,
        };

        var oam = emptyTestOam();

        const x: u8 = @intCast(i + 8);
        const y: u8 = 56;

        oam[i] = .{ y, x };

        errdefer std.debug.print(
            "\nOAM entry={d}\n",
            .{i},
        );

        try runMode2Test(&data, &oam, false);

        try expectMode2Objects(&data, &.{
            .{
                .x = x,
                .y = y,
                .addr = @intCast(i * 4),
            },
        });
    }
}

test "Mode2: object capacity for every eligible count" {
    for (0..41) |eligible_count| {
        var data = ModeData{};
        var oam = emptyTestOam();

        for (0..eligible_count) |i| {
            oam[i] = .{ 16, 8 };
        }

        const expected_count = @min(eligible_count, 10);

        var expected: [10]ScannedOamEntry = undefined;

        for (0..expected_count) |i| {
            expected[i] = .{
                .x = 8,
                .y = 16,
                .addr = @intCast(i * 4),
            };
        }

        errdefer std.debug.print(
            "\nEligible object count={d}\n",
            .{eligible_count},
        );

        try runMode2Test(&data, &oam, false);

        try expectMode2Objects(
            &data,
            expected[0..expected_count],
        );
    }
}

test "Mode2: capacity counts eligible objects only" {
    var data = ModeData{};
    var oam = emptyTestOam();

    for (0..20) |i| {
        oam[i * 2 + 1] = .{ 16, 8 };
    }

    var expected: [10]ScannedOamEntry = undefined;

    for (0..10) |i| {
        expected[i] = .{
            .x = 8,
            .y = 16,
            .addr = @intCast((i * 2 + 1) * 4),
        };
    }

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &expected);
}

test "Mode2: selected objects are sorted by X" {
    var data = ModeData{};
    var oam = emptyTestOam();

    oam[0] = .{ 16, 120 };
    oam[1] = .{ 16, 8 };
    oam[2] = .{ 16, 255 };
    oam[3] = .{ 16, 0 };
    oam[4] = .{ 16, 40 };

    try runMode2Test(&data, &oam, false);

    try expectMode2Objects(&data, &.{
        .{ .x = 0, .y = 16, .addr = 12 },
        .{ .x = 8, .y = 16, .addr = 4 },
        .{ .x = 40, .y = 16, .addr = 16 },
        .{ .x = 120, .y = 16, .addr = 0 },
        .{ .x = 255, .y = 16, .addr = 8 },
    });
}

test "Mode2: equal X coordinates preserve OAM order" {
    var data = ModeData{};
    var oam = emptyTestOam();

    oam[0] = .{ 16, 40 };
    oam[1] = .{ 15, 8 };
    oam[2] = .{ 12, 40 };
    oam[3] = .{ 16, 8 };
    oam[4] = .{ 9, 40 };
    oam[5] = .{ 13, 8 };

    try runMode2Test(&data, &oam, false);

    try expectMode2Objects(&data, &.{
        .{ .x = 8, .y = 15, .addr = 4 },
        .{ .x = 8, .y = 16, .addr = 12 },
        .{ .x = 8, .y = 13, .addr = 20 },
        .{ .x = 40, .y = 16, .addr = 0 },
        .{ .x = 40, .y = 12, .addr = 8 },
        .{ .x = 40, .y = 9, .addr = 16 },
    });
}

test "Mode2: OAM selection priority precedes X sorting" {
    var data = ModeData{};
    var oam = emptyTestOam();

    for (0..11) |i| {
        oam[i] = .{
            16,
            @intCast(100 - i * 10),
        };
    }

    var expected: [10]ScannedOamEntry = undefined;

    for (0..10) |i| {
        expected[i] = .{
            .x = @intCast(10 + i * 10),
            .y = 16,
            .addr = @intCast((9 - i) * 4),
        };
    }

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &expected);
}

test "Mode2: horizontally invisible objects consume capacity" {
    var data = ModeData{};
    var oam = emptyTestOam();

    for (0..10) |i| {
        oam[i] = .{
            16,
            if (i % 2 == 0) 0 else 255,
        };
    }

    // Visible, but too late in OAM order.
    oam[10] = .{ 16, 8 };

    var expected: [10]ScannedOamEntry = undefined;

    for (0..5) |i| {
        expected[i] = .{
            .x = 0,
            .y = 16,
            .addr = @intCast(i * 8),
        };

        expected[i + 5] = .{
            .x = 255,
            .y = 16,
            .addr = @intCast(i * 8 + 4),
        };
    }

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &expected);
}

test "Mode2: previous scanline objects are discarded" {
    var data = ModeData{};
    var oam = emptyTestOam();

    for (0..10) |i| {
        oam[i] = .{ 16, 8 };
    }

    try runMode2Test(&data, &oam, false);

    try std.testing.expectEqual(
        @as(u8, 10),
        data.total_objects_for_this_scanline,
    );

    data.ly = 1;
    data.scanline_duration = 0;
    data.objects_fetched_this_scanline = @splat(true);

    // No objects intersect the next scanline.
    oam = emptyTestOam();

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &.{});
}

test "Mode2: previous scanline objects are replaced" {
    var data = ModeData{};
    var oam = emptyTestOam();

    for (0..10) |i| {
        oam[i] = .{ 16, 8 };
    }

    try runMode2Test(&data, &oam, false);

    try std.testing.expectEqual(
        @as(u8, 10),
        data.total_objects_for_this_scanline,
    );

    data.ly = 1;
    data.scanline_duration = 0;
    data.objects_fetched_this_scanline = @splat(true);

    oam = emptyTestOam();
    oam[39] = .{ 17, 120 };

    try runMode2Test(&data, &oam, false);

    try expectMode2Objects(&data, &.{
        .{ .x = 120, .y = 17, .addr = 156 },
    });
}

test "Mode2: unrelated ModeData fields are preserved" {
    var data = ModeData{
        .ly = 80,
        .window_line_counter = 37,
        .scanline_duration = 4,
        .wy_eq_ly = true,
    };

    var oam = emptyTestOam();

    oam[0] = .{ 96, 8 };

    try runMode2Test(&data, &oam, false);

    try expectMode2Objects(&data, &.{
        .{ .x = 8, .y = 96, .addr = 0 },
    });
}

test "Mode2: DMA blocks OAM throughout the scan" {
    const oam: Mode2TestOam = @splat(.{ 0xFF, 0xFF });

    for ([_]bool{ false, true }) |large_objects| {
        for (0..144) |ly| {
            var data = ModeData{
                .ly = @intCast(ly),
            };

            try runMode2Test(
                &data,
                &oam,
                large_objects,
            );

            try expectMode2Objects(&data, &.{});
        }
    }
}

test "Mode2: DMA does not discard previously selected objects" {
    var data = ModeData{};
    var oam: Mode2TestOam = @splat(.{ 0xFF, 0xFF });

    oam[0] = .{ 16, 80 };
    oam[1] = .{ 16, 40 };
    oam[2] = .{ 16, 120 };

    try runMode2Test(&data, &oam, false);

    try expectMode2Objects(&data, &.{
        .{ .x = 40, .y = 16, .addr = 4 },
        .{ .x = 80, .y = 16, .addr = 0 },
        .{ .x = 120, .y = 16, .addr = 8 },
    });
}

test "Mode2: object selection resumes after DMA" {
    var data = ModeData{};
    var oam = emptyTestOam();

    for (0..30) |i| {
        oam[i] = .{ 0xFF, 0xFF };
    }

    oam[30] = .{ 16, 80 };
    oam[35] = .{ 16, 40 };
    oam[39] = .{ 16, 8 };

    try runMode2Test(&data, &oam, false);

    try expectMode2Objects(&data, &.{
        .{ .x = 8, .y = 16, .addr = 156 },
        .{ .x = 40, .y = 16, .addr = 140 },
        .{ .x = 80, .y = 16, .addr = 120 },
    });
}

test "Mode2: DMA after reaching object capacity" {
    var data = ModeData{};
    var oam: Mode2TestOam = @splat(.{ 0xFF, 0xFF });

    var expected: [10]ScannedOamEntry = undefined;

    for (0..10) |i| {
        oam[i] = .{ 16, 8 };

        expected[i] = .{
            .x = 8,
            .y = 16,
            .addr = @intCast(i * 4),
        };
    }

    try runMode2Test(&data, &oam, false);
    try expectMode2Objects(&data, &expected);
}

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
                .win_bg => self.bg_win_fetcher.tick(ppu, data, &self.bg_win_fifo),
                .obj => self.obj_fetcher.tick(ppu, data, &self.obj_fifo),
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
            if (!ppu.bg_win_enable) {
                return false;
            }
            if (!ppu.win_enable) {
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

            if (which == .bg_win and !ppu.bg_win_enable) {
                return 0;
            }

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

            if (!ppu.bg_win_enable) {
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
    return InnerMode(Ppu, ModeUnion);
}

fn InnerMode(Ppu: type, ModeUnion_c: type) type {
    return struct {
        const This = @This();

        inner: ModeUnion_c,
        data: ModeData,

        pub fn init() This {
            return .{
                .inner = .{ .Mode2 = .init() },
                .data = .{},
            };
        }

        pub fn tick(self: *This, ppu: *const Ppu) void {
            const ppu_interface = PpuInterface.init(ppu);

            if (self.data.ly == ppu_interface.win_viewport.y) {
                self.data.wy_eq_ly = true;
            }

            const next = switch (self.inner) {
                inline else => |*mode| mode.tick(&self.data, ppu_interface),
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

test "Mode orchestrator setup + latches ly coincidence" {
    const TestModeUnion = union(STAT.PPUMode) {
        const TestModeUnion = @This();

        Mode0: struct {
            fn init() @This() {
                return .{};
            }
            fn tick(_: @This(), _: anytype, _: anytype) ?TestModeUnion {
                return null;
            }
        },
        Mode1: struct {
            fn init() @This() {
                return .{};
            }
            fn tick(_: @This(), _: anytype, _: anytype) ?TestModeUnion {
                return null;
            }
        },
        Mode2: struct {
            fn init() @This() {
                return .{};
            }
            fn tick(_: @This(), _: anytype, _: anytype) ?TestModeUnion {
                return null;
            }
        },
        Mode3: struct {
            fn init() @This() {
                return .{};
            }
            fn tick(_: @This(), _: anytype, _: anytype) ?TestModeUnion {
                return null;
            }
        },
    };

    const TestMode = InnerMode(TestPpu, TestModeUnion);

    var mmu = TestPpu.Mmu{};
    var vid = TestPpu.VideoBackend{};
    var ppu = TestPpu.init(&mmu, &vid);
    var mode = TestMode.init();

    ppu.win_viewport.y.set(22);

    mode.data.ly = 20;
    mode.tick(&ppu);
    try std.testing.expectEqual(mode.data.wy_eq_ly, false);

    mode.data.ly = 22;
    mode.tick(&ppu);
    try std.testing.expectEqual(mode.data.wy_eq_ly, true);

    mode.data.ly = 20;
    mode.tick(&ppu);
    try std.testing.expectEqual(mode.data.wy_eq_ly, true);

    mode.data.ly = 22;
    mode.tick(&ppu);
    try std.testing.expectEqual(mode.data.wy_eq_ly, true);
}
