const std = @import("std");
const lib = @import("lib");

const util = @import("testutil.zig");

const Container = lib.Container(.{
    .video_backend = .gif,
    .debugger = .mock,
});

test "sanity" {
    var container = Container.init();
    var video = container.get_video_backend();

    try video.setup(std.testing.allocator);
    defer video.deinit();

    for (0..120) |frame| {
        for (0..144) |y| {
            for (0..160) |x| {
                const pixel: u2 = @intCast(
                    if (y < 72)
                        if (x < 80)
                            (x + frame) % 2 * 3
                        else
                            1 + (y / 4) % 2
                    else if (x < 80)
                        ((x / 8 + y / 8) % 2) * 3
                    else
                        (x - 80) / 20,
                );

                video.submit(pixel);
            }
        }
    }

    const tmp_file = "/tmp/sanity.gif";
    try video.writeToDisk(std.testing.io, tmp_file);
    try util.expectIdenticalFiles("res/sanity.gif", std.testing.io, "/tmp/sanity.gif", std.testing.allocator);
}

fn runPpu(ppu: *Container.Ppu, dots: usize) void {
    var divider: u2 = 0;
    for (0..dots) |_| {
        ppu.tick(divider);
        divider +%= 1;
    }
}

var vram_array: [Container.InternalMemory.VRAM_SIZE * 2]u8 = undefined;
var wram_array: [Container.InternalMemory.WRAM_SIZE * 2]u8 = undefined;
var hram_array: [Container.InternalMemory.HRAM_SIZE * 2]u8 = undefined;
var oam_array: [Container.InternalMemory.OAM_SIZE * 2]u8 = undefined;

const dots_per_line = 456;
const dots_per_frame = 70224;

const PpuFlags = packed struct(u8) {
    bg_win_enable: bool = false,
    obj_enable: bool = false,
    tall_objs: bool = false,
    bg_tilemap_area_low: bool = false,
    bg_win_tile_data_method_unsigned: bool = false,
    win_enable: bool = false,
    win_tilemap_area_low: bool = false,
    ppu_enable: bool = false,
};

const Point2D = struct { x: u8 = 0, y: u8 = 0 };

const Tile = struct {
    data: [16]u8,

    fn blank() Tile {
        return .{ .data = @splat(0) };
    }

    fn ascii(comptime alphabet: []const u8, comptime map: []const u8) Tile {
        return .{ .data = comptime blk: {
            var data: [16]u8 = @splat(0);

            if (alphabet.len != 4) {
                @compileError("palette must be 4 characters");
            }

            for (0..4) |a| {
                for (a + 1..4) |b| {
                    if (alphabet[a] == alphabet[b]) {
                        @compileError("ambiguous alphabet");
                    }
                }
            }

            var i = 0;

            for (map) |c| {
                if (c == '\n') {
                    if (i % 8 != 0) {
                        @compileError("malformed ascii map");
                    }
                    continue;
                }

                const hi, const lo = switch (c) {
                    alphabet[0] => .{ false, false },
                    alphabet[1] => .{ false, true },
                    alphabet[2] => .{ true, false },
                    alphabet[3] => .{ true, true },
                    else => @compileError("ascii map contains non palette characters"),
                };

                const bit = 7 - i % 8;
                const row = i / 8;

                if (row >= 8) {
                    @compileError("too many rows");
                }

                if (lo) {
                    data[row * 2] |= 1 << bit;
                }

                if (hi) {
                    data[row * 2 + 1] |= 1 << bit;
                }

                i += 1;
            }

            if (i != 64) {
                @compileError("incomplete map");
            }

            break :blk data;
        } };
    }

    fn procedural(comptime pixel: *const fn (usize, usize) u2) Tile {
        return .{ .data = comptime blk: {
            var data: [16]u8 = @splat(0);

            for (0..8) |y| {
                for (0..8) |x| {
                    const p = pixel(x, y);
                    const bit = 7 - x;
                    if (p & 0b01 != 0) {
                        data[y * 2] |= 1 << bit;
                    }
                    if (p & 0b10 != 0) {
                        data[y * 2 + 1] |= 1 << bit;
                    }
                }
            }

            break :blk data;
        } };
    }

    fn fromMem(mem: []const u8) Tile {
        var self = Tile{ .data = undefined };
        @memcpy(&self.data, mem);
        return self;
    }

    fn toMem(self: Tile, mem: []u8) void {
        @memcpy(mem, &self.data);
    }

    fn invert(self: *Tile) void {
        for (&self.data) |*p| {
            p.* = ~p.*;
        }
    }
};

const DotAction = struct {
    const Action = *const fn (*Container, *const anyopaque) bool;

    fn CombineActions(comptime actions: []const Action) Action {
        const combiner = struct {
            fn combined(container: *Container, args: *const anyopaque) bool {
                inline for (actions) |action| {
                    if (action(container, args)) {
                        return true;
                    }
                }
                return false;
            }
        };
        return &combiner.combined;
    }

    dot: usize,
    action: Action,
    args: *const anyopaque = undefined,
};

const TestPpuArgs = struct {
    container: *Container,
    ppu_flags: PpuFlags,
    bg_viewport: Point2D = .{},
    win_viewport: Point2D = .{},
    oam: ?[]const u8 = null,
    low_tilemap: ?[]const u8 = null,
    high_tilemap: ?[]const u8 = null,
    tile_block_1: ?[]const Tile = null,
    tile_block_2: ?[]const Tile = null,
    tile_block_3: ?[]const Tile = null,
    plan: []const DotAction,
};

fn testPpu(comptime name: []const u8, args: TestPpuArgs) !void {
    var cpu_mmu = args.container.get_cpu_mmu();
    var ppu = args.container.get_ppu();
    var memory = args.container.get_internal_memory();
    var video = args.container.get_video_backend();

    ppu.should_panic();

    try memory.setMemory(&vram_array, &wram_array, &hram_array, &oam_array);
    try video.setup(std.testing.allocator);
    defer video.deinit();

    if (args.oam) |data| {
        for (0xFE00..0xFEA0) |addr| {
            cpu_mmu.write(@intCast(addr), data[addr - 0xFE00]);
        }
    } else {
        for (0xFE00..0xFEA0) |addr| {
            cpu_mmu.write(@intCast(addr), 0xFF);
        }
    }

    if (args.low_tilemap) |data| {
        for (0x9800..0x9C00) |addr| {
            cpu_mmu.write(@intCast(addr), data[addr - 0x9800]);
        }
    }

    if (args.high_tilemap) |data| {
        for (0x9C00..0xA000) |addr| {
            cpu_mmu.write(@intCast(addr), data[addr - 0x9C00]);
        }
    }

    if (args.tile_block_1) |data| {
        for (0x8000..0x8800) |addr| {
            const rel = addr - 0x8000;
            cpu_mmu.write(@intCast(addr), data[rel / 16].data[rel % 16]);
        }
    }

    if (args.tile_block_2) |data| {
        for (0x8800..0x9000) |addr| {
            const rel = addr - 0x8800;
            cpu_mmu.write(@intCast(addr), data[rel / 16].data[rel % 16]);
        }
    }

    if (args.tile_block_3) |data| {
        for (0x9000..0x9800) |addr| {
            const rel = addr - 0x9000;
            cpu_mmu.write(@intCast(addr), data[rel / 16].data[rel % 16]);
        }
    }

    cpu_mmu.write(0xFF40, @bitCast(args.ppu_flags));

    // disable interrupts
    cpu_mmu.write(0xFF41, 0x00);

    cpu_mmu.write(0xFF42, args.bg_viewport.y);
    cpu_mmu.write(0xFF43, args.bg_viewport.x);

    cpu_mmu.write(0xFF4A, args.win_viewport.y);
    cpu_mmu.write(0xFF4B, args.win_viewport.x);

    // lyc
    cpu_mmu.write(0xFF45, 0x00);

    // identity pallettes
    cpu_mmu.write(0xFF47, 0xE4);
    cpu_mmu.write(0xFF48, 0xE4);
    cpu_mmu.write(0xFF49, 0xE4);

    var current_dot: usize = 0;
    for (args.plan) |p| {
        if (p.dot < current_dot) {
            @panic("unsorted plan");
        }

        const remaining = p.dot - current_dot;
        if (remaining > 0) {
            runPpu(ppu, remaining);
        }
        current_dot += remaining;

        if (p.action(args.container, p.args)) {
            std.debug.print("action requested abort\n", .{});
        }
    }

    const tmp_filename = std.fmt.comptimePrint("/tmp/{s}.gif", .{name});
    const res_filename = std.fmt.comptimePrint("res/{s}.gif", .{name});

    try video.writeToDisk(std.testing.io, tmp_filename);
    try util.expectIdenticalFiles(res_filename, std.testing.io, tmp_filename, std.testing.allocator);
}

fn noopAction(_: *Container, _: *const anyopaque) bool {
    return false;
}

test "one tile background" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
    };

    // bg tile map all tile 0
    const low_tilemap: [0x400]u8 = @splat(0);

    var tile_block_1: [128]Tile = @splat(.blank());
    tile_block_1[0] = .ascii(".oO@",
        \\.oO@.oO@
        \\.oO@.oO@
        \\.oO@.oO@
        \\.oO@.oO@
        \\.oO@.oO@
        \\.oO@.oO@
        \\.oO@.oO@
        \\.oO@.oO@
    );

    const plan = [_]DotAction{
        .{
            .dot = dots_per_frame * 60,
            .action = &noopAction,
        },
    };

    try testPpu(
        "oneTileBackground",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .tile_block_1 = &tile_block_1,
            .plan = &plan,
        },
    );
}

fn scrollBgDiagAction(container: *Container, _: *const anyopaque) bool {
    const X_ADDR = 0xFF43;
    const Y_ADDR = 0xFF42;

    var cpu_mmu = container.get_cpu_mmu();

    const x = cpu_mmu.read(X_ADDR);
    const y = cpu_mmu.read(Y_ADDR);

    cpu_mmu.write(X_ADDR, x +% 1);
    cpu_mmu.write(Y_ADDR, y +% 1);

    return false;
}

test "four tile scrolling background" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
    };

    // bg tile map alternates tiles 0-3
    const low_tilemap = blk: {
        var data: [0x400]u8 = undefined;
        for (0..0x400) |i| {
            data[i] = @intCast(i % 4);
        }
        break :blk data;
    };

    var tile_block_1: [128]Tile = @splat(.blank());
    tile_block_1[0] = .ascii(".oO@",
        \\@.......
        \\@@......
        \\@@@.....
        \\@@@@....
        \\@@@@@...
        \\@@@@@@..
        \\@@@@@@@.
        \\@@@@@@@@
    );
    tile_block_1[1] = .ascii(".oO@",
        \\oooooooo
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\oooooooo
    );
    tile_block_1[2] = .ascii(".oO@",
        \\O.......
        \\.O......
        \\..O.....
        \\...O....
        \\....O...
        \\.....O..
        \\......O.
        \\.......O
    );
    tile_block_1[3] = .ascii(".oO@",
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
    );

    const plan = blk: {
        var data: [512]DotAction = undefined;
        for (0..511) |i| {
            data[i] = .{
                .dot = dots_per_frame * (i + 1),
                .action = &scrollBgDiagAction,
            };
        }
        data[511].dot = dots_per_frame * 512;
        data[511].action = &noopAction;
        break :blk data;
    };

    try testPpu(
        "fourTileScrollingBackground",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .tile_block_1 = &tile_block_1,
            .plan = &plan,
        },
    );
}

fn TilePixel(comptime id: usize) type {
    return struct {
        fn pixel(x: usize, y: usize) u2 {
            // Orientation markers.
            if (y == 0) {
                return switch (x) {
                    0 => 3,
                    7 => 1,
                    else => 0,
                };
            }

            // Unique tile identifier.
            if (y == 1 and x < 5) {
                return @truncate(id >> @intCast(x * 2));
            }

            // Index-dependent geometric pattern.
            return @truncate(
                (id * (x + 1) +
                    (id >> 3) * (y + 1) +
                    x * y + y * y) ^
                    (id >> @intCast(x % 7)),
            );
        }
    };
}

fn setLcdcBit(container: *Container, bit: u3, enabled: bool) void {
    const LCDC_ADDR = 0xFF40;
    const mask: u8 = @as(u8, 1) << bit;

    var cpu_mmu = container.get_cpu_mmu();
    const lcdc = cpu_mmu.read(LCDC_ADDR);

    cpu_mmu.write(
        LCDC_ADDR,
        if (enabled) lcdc | mask else lcdc & ~mask,
    );
}

fn setSignedBgAddressing(container: *Container, _: *const anyopaque) bool {
    setLcdcBit(container, 4, false);
    return false;
}

fn setUnsignedBgAddressing(container: *Container, _: *const anyopaque) bool {
    setLcdcBit(container, 4, true);
    return false;
}

fn setBgTileMapHigh(container: *Container, _: *const anyopaque) bool {
    setLcdcBit(container, 3, true);
    return false;
}

fn setBgTileMapLow(container: *Container, _: *const anyopaque) bool {
    setLcdcBit(container, 3, false);
    return false;
}

test "bg addressing" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
    };

    const low_tilemap, const high_tilemap = blk: {
        var low_data: [0x400]u8 = undefined;
        var high_data: [0x400]u8 = undefined;

        for (0..0x400) |i| {
            const x = i % 32;
            const y = i / 32;

            low_data[i] = @truncate(x + y * 13);
            high_data[i] = @truncate(255 - x + y * 17);
        }

        break :blk .{ low_data, high_data };
    };

    const tile_block: [3][128]Tile = comptime blk: {
        @setEvalBranchQuota(1_000_000);
        var data: [3][128]Tile = undefined;
        for (0..3) |block| {
            for (0..128) |i| {
                data[block][i] = Tile.procedural(TilePixel(block * 128 + i).pixel);
            }
        }
        break :blk data;
    };

    const plan = comptime blk: {
        var data: [1024]DotAction = undefined;

        for (0..data.len) |i| {
            const frame = i + 1;

            const action = switch (frame) {
                256 => DotAction.CombineActions(&.{
                    &scrollBgDiagAction,
                    &setSignedBgAddressing,
                }),
                512 => DotAction.CombineActions(&.{
                    &scrollBgDiagAction,
                    &setBgTileMapHigh,
                    &setUnsignedBgAddressing,
                }),
                768 => DotAction.CombineActions(&.{
                    &scrollBgDiagAction,
                    &setSignedBgAddressing,
                }),
                1024 => &noopAction,
                else => &scrollBgDiagAction,
            };

            data[i] = .{
                .dot = dots_per_frame * frame,
                .action = action,
            };
        }

        break :blk data;
    };

    try testPpu(
        "bgAddressing",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .high_tilemap = &high_tilemap,
            .tile_block_1 = &tile_block[0],
            .tile_block_2 = &tile_block[1],
            .tile_block_3 = &tile_block[2],
            .plan = &plan,
        },
    );
}

fn setBgp(container: *Container, args: *const anyopaque) bool {
    const BGP_ADDR = 0xFF47;
    const val: *const u8 = @ptrCast(@alignCast(args));

    var cpu_mmu = container.get_cpu_mmu();

    cpu_mmu.write(BGP_ADDR, val.*);

    return false;
}

fn disableBg(container: *Container, _: *const anyopaque) bool {
    setLcdcBit(container, 0, false);
    return false;
}

fn enableBg(container: *Container, _: *const anyopaque) bool {
    setLcdcBit(container, 0, true);
    return false;
}

fn invertTiles(container: *Container, _: *const anyopaque) bool {
    const ADDR = 0x8000;

    var cpu_mmu = container.get_cpu_mmu();

    for (0..4) |i| {
        const addr: u16 = @as(u16, @intCast(i)) * 16 + ADDR;

        var mem: [16]u8 = undefined;
        for (0..mem.len) |j| {
            const offset: u16 = @intCast(j);
            mem[j] = cpu_mmu.read(addr + offset);
        }

        var tile = Tile.fromMem(&mem);
        tile.invert();
        tile.toMem(&mem);

        for (0..mem.len) |j| {
            const offset: u16 = @intCast(j);
            cpu_mmu.write(addr + offset, mem[j]);
        }
    }

    return false;
}

fn alterTileMap(container: *Container, _: *const anyopaque) bool {
    const ADDR = 0x9800;

    var cpu_mmu = container.get_cpu_mmu();

    for (0..0x400) |i| {
        const addr: u16 = @intCast(ADDR + i);
        const val = cpu_mmu.read(addr);
        cpu_mmu.write(addr, 3 - val);
    }

    return false;
}

test "bg state" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
    };

    // bg tile map alternates tiles 0-3
    const low_tilemap = blk: {
        var data: [0x400]u8 = undefined;
        for (0..0x400) |i| {
            data[i] = @intCast(i % 4);
        }
        break :blk data;
    };

    var tile_block_1: [128]Tile = @splat(.blank());
    tile_block_1[0] = .ascii(".oO@",
        \\@.......
        \\@@......
        \\@@@.....
        \\@@@@....
        \\@@@@@...
        \\@@@@@@..
        \\@@@@@@@.
        \\@@@@@@@@
    );
    tile_block_1[1] = .ascii(".oO@",
        \\oooooooo
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\oooooooo
    );
    tile_block_1[2] = .ascii(".oO@",
        \\O.......
        \\.O......
        \\..O.....
        \\...O....
        \\....O...
        \\.....O..
        \\......O.
        \\.......O
    );
    tile_block_1[3] = .ascii(".oO@",
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
    );

    const plan = comptime blk: {
        var data: [13]DotAction = undefined;

        for (0..data.len) |i| {
            const frame = i + 1;

            const action = switch (frame) {
                1...6 => &setBgp,
                7 => DotAction.CombineActions(&.{
                    &disableBg,
                    &setBgp,
                }),
                8 => DotAction.CombineActions(&.{
                    &invertTiles,
                    &setBgp,
                }),
                9 => &enableBg,
                10 => &invertTiles,
                11 => &alterTileMap,
                else => &noopAction,
            };

            const bgp_values = [_]u8{ 0x39, 0x4E, 0x93, 0x00, 0xFF };
            const default_bgp_value: u8 = 0xE4;
            const args: *const u8 = switch (frame) {
                1...5 => &bgp_values[i],
                7 => &bgp_values[4],
                else => &default_bgp_value,
            };

            const vblank_action_dot = dots_per_line * 145;

            data[i] = .{
                .dot = if (frame == 13) dots_per_frame * frame else dots_per_frame * i + vblank_action_dot,
                .action = action,
                .args = @ptrCast(args),
            };
        }

        break :blk data;
    };

    try testPpu(
        "bgState",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .tile_block_1 = &tile_block_1,
            .plan = &plan,
        },
    );
}

fn setScx(container: *Container, args: *const anyopaque) bool {
    const SCX_ADDR = 0xFF43;
    const val: *const u8 = @ptrCast(args);

    var cpu_mmu = container.get_cpu_mmu();
    cpu_mmu.write(SCX_ADDR, val.*);

    return false;
}

fn setScy(container: *Container, args: *const anyopaque) bool {
    const SCY_ADDR = 0xFF42;
    const val: *const u8 = @ptrCast(args);

    var cpu_mmu = container.get_cpu_mmu();
    cpu_mmu.write(SCY_ADDR, val.*);

    return false;
}

fn resetBgState(container: *Container, _: *const anyopaque) bool {
    var cpu_mmu = container.get_cpu_mmu();

    cpu_mmu.write(0xFF42, 0);
    cpu_mmu.write(0xFF43, 0);
    cpu_mmu.write(0xFF47, 0xE4);

    setLcdcBit(container, 0, true);
    setLcdcBit(container, 3, false);
    setLcdcBit(container, 4, true);

    return false;
}

test "bg raster" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
    };

    const low_tilemap, const high_tilemap = blk: {
        var low_data: [0x400]u8 = undefined;
        var high_data: [0x400]u8 = undefined;

        for (0..0x400) |i| {
            const x = i % 32;
            const y = i / 32;

            low_data[i] = @intCast((x + y) % 4);
            high_data[i] = @intCast((3 + y - x % 4) % 4);
        }

        break :blk .{ low_data, high_data };
    };

    var tile_block_1: [128]Tile = @splat(.blank());

    tile_block_1[0] = .ascii(".oO@",
        \\@.......
        \\@@......
        \\@@@.....
        \\@@@@....
        \\@@@@@...
        \\@@@@@@..
        \\@@@@@@@.
        \\@@@@@@@@
    );

    tile_block_1[1] = .ascii(".oO@",
        \\oooooooo
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\oooooooo
    );

    tile_block_1[2] = .ascii(".oO@",
        \\O.......
        \\.O......
        \\..O.....
        \\...O....
        \\....O...
        \\.....O..
        \\......O.
        \\.......O
    );

    tile_block_1[3] = .ascii(".oO@",
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
    );

    // Signed addressing uses inverted versions
    // of the original four tiles.
    var tile_block_3 = tile_block_1;

    for (tile_block_3[0..4]) |*tile| {
        tile.invert();
    }

    const plan = comptime blk: {
        const frame_count = 9;
        const actions_per_frame = 4;

        const hblank_action_dot = 400;
        const vblank_action_dot = dots_per_line * 145;

        const bgp_values = [_]u8{
            0x39, 0x4E, 0x93,
        };

        const scroll_values = [_]u8{
            5, 17, 251,
        };

        const dummy: u8 = 0;

        var data: [frame_count * actions_per_frame]DotAction =
            undefined;

        for (0..frame_count) |frame| {
            for (0..actions_per_frame) |band| {
                const i = frame * actions_per_frame + band;

                const action = if (band == 3)
                    switch (frame) {
                        // Restore the inverted tiles as well.
                        7 => DotAction.CombineActions(&.{
                            &invertTiles,
                            &resetBgState,
                        }),
                        8 => &noopAction,
                        else => &resetBgState,
                    }
                else switch (frame) {
                    1 => &setBgp,
                    2 => &setScx,
                    3 => &setScy,

                    4 => if (band % 2 == 0)
                        &setBgTileMapHigh
                    else
                        &setBgTileMapLow,

                    5 => if (band % 2 == 0)
                        &setSignedBgAddressing
                    else
                        &setUnsignedBgAddressing,

                    6 => if (band % 2 == 0)
                        &disableBg
                    else
                        &enableBg,

                    7 => &invertTiles,

                    else => &noopAction,
                };

                const args: *const u8 = if (band == 3)
                    &dummy
                else switch (frame) {
                    1 => &bgp_values[band],
                    2, 3 => &scroll_values[band],
                    else => &dummy,
                };

                const dot = if (band == 3)
                    if (frame == frame_count - 1)
                        dots_per_frame * frame_count
                    else
                        dots_per_frame * frame +
                            vblank_action_dot
                else
                    dots_per_frame * frame +
                        dots_per_line * ((band + 1) * 36 - 1) +
                        hblank_action_dot;

                data[i] = .{
                    .dot = dot,
                    .action = action,
                    .args = @ptrCast(args),
                };
            }
        }

        break :blk data;
    };

    try testPpu(
        "bgRaster",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .high_tilemap = &high_tilemap,
            .tile_block_1 = &tile_block_1,
            .tile_block_3 = &tile_block_3,
            .plan = &plan,
        },
    );
}

test "one tile window" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
        .win_enable = true,
        .win_tilemap_area_low = true,
    };

    const low_tilemap: [0x400]u8 = @splat(0);
    const high_tilemap: [0x400]u8 = @splat(1);

    var tile_block_1: [128]Tile = @splat(.blank());

    // Background: checkerboard.
    tile_block_1[0] = .ascii(".oO@",
        \\....oooo
        \\....oooo
        \\....oooo
        \\....oooo
        \\oooo....
        \\oooo....
        \\oooo....
        \\oooo....
    );

    // Window: diagonal stripe.
    tile_block_1[1] = .ascii(".oO@",
        \\@OOOOOOO
        \\O@OOOOOO
        \\OO@OOOOO
        \\OOO@OOOO
        \\OOOO@OOO
        \\OOOOO@OO
        \\OOOOOO@O
        \\OOOOOOO@
    );

    const plan = [_]DotAction{
        .{
            .dot = dots_per_frame,
            .action = &noopAction,
        },
    };

    try testPpu(
        "oneTileWindow",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .high_tilemap = &high_tilemap,
            .tile_block_1 = &tile_block_1,
            .win_viewport = .{ .x = 47, .y = 32 },
            .plan = &plan,
        },
    );
}

const WindowPosition = struct {
    x: u8,
    y: u8,
};

fn setWindowPosition(container: *Container, args: *const anyopaque) bool {
    const pos: *const WindowPosition = @ptrCast(@alignCast(args));

    var cpu_mmu = container.get_cpu_mmu();
    cpu_mmu.write(0xFF4B, pos.x);
    cpu_mmu.write(0xFF4A, pos.y);

    return false;
}

test "window positioning" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
        .win_enable = true,
        .win_tilemap_area_low = true,
    };

    const low_tilemap: [0x400]u8 = @splat(4);

    const high_tilemap: [0x400]u8 = blk: {
        var data: [0x400]u8 = undefined;

        for (&data, 0..) |*val, i| {
            const x = i % 32;
            const y = i / 32;

            val.* = @intCast((x + y) % 4);
        }

        break :blk data;
    };

    var tile_block_1: [128]Tile = @splat(.blank());

    tile_block_1[0] = .ascii(".oO@",
        \\@.......
        \\@@......
        \\@@@.....
        \\@@@@....
        \\@@@@@...
        \\@@@@@@..
        \\@@@@@@@.
        \\@@@@@@@@
    );

    tile_block_1[1] = .ascii(".oO@",
        \\oooooooo
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\oooooooo
    );

    tile_block_1[2] = .ascii(".oO@",
        \\O.......
        \\.O......
        \\..O.....
        \\...O....
        \\....O...
        \\.....O..
        \\......O.
        \\.......O
    );

    tile_block_1[3] = .ascii(".oO@",
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
    );

    tile_block_1[4] = .ascii(".oO@",
        \\....oooo
        \\....oooo
        \\....oooo
        \\....oooo
        \\oooo....
        \\oooo....
        \\oooo....
        \\oooo....
    );

    const positions = [_]WindowPosition{
        // Baseline.
        .{ .x = 47, .y = 32 },

        // Horizontal positioning.
        .{ .x = 7, .y = 32 },
        .{ .x = 8, .y = 32 },
        .{ .x = 15, .y = 32 },
        .{ .x = 80, .y = 32 },
        .{ .x = 165, .y = 32 },
        .{ .x = 167, .y = 32 },
        .{ .x = 255, .y = 32 },

        // Vertical positioning.
        .{ .x = 47, .y = 0 },
        .{ .x = 47, .y = 1 },
        .{ .x = 47, .y = 7 },
        .{ .x = 47, .y = 8 },
        .{ .x = 47, .y = 142 },
        .{ .x = 47, .y = 143 },
        .{ .x = 47, .y = 144 },
        .{ .x = 47, .y = 255 },

        // Combined boundaries.
        .{ .x = 7, .y = 0 },
        .{ .x = 165, .y = 143 },

        // Restore baseline.
        .{ .x = 47, .y = 32 },
    };

    const plan = comptime blk: {
        const vblank_action_dot = dots_per_line * 145;

        var data: [positions.len]DotAction = undefined;

        for (0..positions.len - 1) |i| {
            data[i] = .{
                .dot = dots_per_frame * i + vblank_action_dot,
                .action = &setWindowPosition,
                .args = @ptrCast(&positions[i + 1]),
            };
        }

        data[positions.len - 1] = .{
            .dot = dots_per_frame * positions.len,
            .action = &noopAction,
        };

        break :blk data;
    };

    try testPpu(
        "winPositioning",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .high_tilemap = &high_tilemap,
            .tile_block_1 = &tile_block_1,
            .win_viewport = .{
                .x = positions[0].x,
                .y = positions[0].y,
            },
            .plan = &plan,
        },
    );
}

fn setLcdc(container: *Container, args: *const anyopaque) bool {
    const val: *const u8 = @ptrCast(args);

    var cpu_mmu = container.get_cpu_mmu();
    cpu_mmu.write(0xFF40, val.*);

    return false;
}

test "window addressing" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
        .win_enable = true,
    };

    const low_tilemap, const high_tilemap = blk: {
        var low_data: [0x400]u8 = undefined;
        var high_data: [0x400]u8 = undefined;

        for (0..0x400) |i| {
            const x = i % 32;
            const y = i / 32;

            low_data[i] = @intCast((x + y) % 4);
            high_data[i] = @intCast((3 + y - x % 4) % 4);
        }

        break :blk .{ low_data, high_data };
    };

    var tile_block_1: [128]Tile = @splat(.blank());

    tile_block_1[0] = .ascii(".oO@",
        \\@.......
        \\@@......
        \\@@@.....
        \\@@@@....
        \\@@@@@...
        \\@@@@@@..
        \\@@@@@@@.
        \\@@@@@@@@
    );

    tile_block_1[1] = .ascii(".oO@",
        \\oooooooo
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\oooooooo
    );

    tile_block_1[2] = .ascii(".oO@",
        \\O.......
        \\.O......
        \\..O.....
        \\...O....
        \\....O...
        \\.....O..
        \\......O.
        \\.......O
    );

    tile_block_1[3] = .ascii(".oO@",
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
    );

    var tile_block_3 = tile_block_1;

    for (tile_block_3[0..4]) |*tile| {
        tile.invert();
    }

    const lcdc_values = [_]u8{
        0xB1, // BG low,  WIN low,  unsigned
        0xF1, // BG low,  WIN high, unsigned
        0xF9, // BG high, WIN high, unsigned
        0xB9, // BG high, WIN low,  unsigned
        0xA9, // BG high, WIN low,  signed
        0xE9, // BG high, WIN high, signed
        0xE1, // BG low,  WIN high, signed
        0xA1, // BG low,  WIN low,  signed
        0xB1, // Restore baseline
    };

    const plan = comptime blk: {
        const vblank_action_dot = dots_per_line * 145;

        var data: [lcdc_values.len]DotAction = undefined;

        for (0..lcdc_values.len - 1) |i| {
            data[i] = .{
                .dot = dots_per_frame * i + vblank_action_dot,
                .action = &setLcdc,
                .args = @ptrCast(&lcdc_values[i + 1]),
            };
        }

        data[lcdc_values.len - 1] = .{
            .dot = dots_per_frame * lcdc_values.len,
            .action = &noopAction,
        };

        break :blk data;
    };

    try testPpu(
        "winAddressing",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .high_tilemap = &high_tilemap,
            .tile_block_1 = &tile_block_1,
            .tile_block_3 = &tile_block_3,
            .bg_viewport = .{ .x = 13, .y = 19 },
            .win_viewport = .{ .x = 47, .y = 32 },
            .plan = &plan,
        },
    );
}

fn alterWindowTileMap(container: *Container, _: *const anyopaque) bool {
    var cpu_mmu = container.get_cpu_mmu();

    for (0..0x400) |i| {
        const addr: u16 = 0x9C00 + @as(u16, @intCast(i));
        const val = cpu_mmu.read(addr);

        cpu_mmu.write(addr, 3 - val);
    }

    return false;
}

fn scrollBackground(container: *Container, _: *const anyopaque) bool {
    var cpu_mmu = container.get_cpu_mmu();

    cpu_mmu.write(0xFF43, 5);
    cpu_mmu.write(0xFF42, 13);

    return false;
}

fn restoreBackground(container: *Container, _: *const anyopaque) bool {
    var cpu_mmu = container.get_cpu_mmu();

    cpu_mmu.write(0xFF40, 0xD1);
    cpu_mmu.write(0xFF47, 0xE4);

    return false;
}

fn resetBgScroll(container: *Container, _: *const anyopaque) bool {
    var cpu_mmu = container.get_cpu_mmu();

    cpu_mmu.write(0xFF43, 0);
    cpu_mmu.write(0xFF42, 0);

    return false;
}

test "window state" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
        .win_enable = true,
        .win_tilemap_area_low = true,
    };

    const low_tilemap: [0x400]u8 = @splat(4);

    const high_tilemap: [0x400]u8 = blk: {
        var data: [0x400]u8 = undefined;

        for (&data, 0..) |*val, i| {
            const x = i % 32;
            const y = i / 32;

            val.* = @intCast((x + y) % 4);
        }

        break :blk data;
    };

    var tile_block_1: [128]Tile = @splat(.blank());

    tile_block_1[0] = .ascii(".oO@",
        \\@.......
        \\@@......
        \\@@@.....
        \\@@@@....
        \\@@@@@...
        \\@@@@@@..
        \\@@@@@@@.
        \\@@@@@@@@
    );

    tile_block_1[1] = .ascii(".oO@",
        \\oooooooo
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\o......o
        \\oooooooo
    );

    tile_block_1[2] = .ascii(".oO@",
        \\O.......
        \\.O......
        \\..O.....
        \\...O....
        \\....O...
        \\.....O..
        \\......O.
        \\.......O
    );

    tile_block_1[3] = .ascii(".oO@",
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
        \\@@@@@@@@
        \\OOOOOOOO
        \\oooooooo
        \\........
    );

    tile_block_1[4] = .ascii(".oO@",
        \\....oooo
        \\....oooo
        \\....oooo
        \\....oooo
        \\oooo....
        \\oooo....
        \\oooo....
        \\oooo....
    );

    const plan = comptime blk: {
        const frame_count = 14;
        const vblank_action_dot = dots_per_line * 145;

        const lcdc_default: u8 = 0xF1;
        const lcdc_win_disabled: u8 = 0xD1;
        const lcdc_bg_disabled: u8 = 0xF0;
        const lcdc_both_disabled: u8 = 0xD0;

        const bgp_inverted: u8 = 0x1B;
        const bgp_black: u8 = 0xFF;

        var data: [frame_count]DotAction = undefined;

        for (0..frame_count) |i| {
            const frame = i + 1;

            const action = switch (frame) {
                1 => &setLcdc,
                2 => &scrollBackground,
                3 => &setLcdc,
                4, 5 => &setBgp,
                6, 7 => &setLcdc,
                8 => &restoreBackground,
                9 => &setLcdc,
                10, 11 => &invertTiles,
                12 => &alterWindowTileMap,
                13 => DotAction.CombineActions(&.{
                    &alterWindowTileMap,
                    &resetBgScroll,
                }),
                else => &noopAction,
            };

            data[i] = .{
                .dot = if (frame == frame_count)
                    dots_per_frame * frame
                else
                    dots_per_frame * i + vblank_action_dot,
                .action = action,
            };

            switch (frame) {
                1 => data[i].args = @ptrCast(&lcdc_win_disabled),
                3, 9 => data[i].args = @ptrCast(&lcdc_default),
                4 => data[i].args = @ptrCast(&bgp_inverted),
                5 => data[i].args = @ptrCast(&bgp_black),
                6 => data[i].args = @ptrCast(&lcdc_bg_disabled),
                7 => data[i].args = @ptrCast(&lcdc_both_disabled),
                else => {},
            }
        }

        break :blk data;
    };

    try testPpu(
        "winState",
        .{
            .container = &container,
            .ppu_flags = ppu,
            .low_tilemap = &low_tilemap,
            .high_tilemap = &high_tilemap,
            .tile_block_1 = &tile_block_1,
            .bg_viewport = .{ .x = 0, .y = 0 },
            .win_viewport = .{ .x = 47, .y = 32 },
            .plan = &plan,
        },
    );
}
