const std = @import("std");
const lib = @import("lib");

const util = @import("testutil.zig");

const Container = lib.Container(.{
    .video_backend = .gif,
    .debugger = .mock,
});

// test "sanity" {
//     var container = Container.init();
//     var video = container.get_video_backend();

//     try video.setup(std.testing.allocator);
//     defer video.deinit();

//     for (0..120) |frame| {
//         for (0..144) |y| {
//             for (0..160) |x| {
//                 const pixel: u2 = @intCast(
//                     if (y < 72)
//                         if (x < 80)
//                             (x + frame) % 2 * 3
//                         else
//                             1 + (y / 4) % 2
//                     else if (x < 80)
//                         ((x / 8 + y / 8) % 2) * 3
//                     else
//                         (x - 80) / 20,
//                 );

//                 video.submit(pixel);
//             }
//         }
//     }

//     const tmp_file = "/tmp/sanity.gif";
//     try video.writeToDisk(std.testing.io, tmp_file);
// }

const RunPpuData = struct {
    mode0: usize = 0,
    mode1: usize = 0,
    mode2: usize = 0,
    mode3: usize = 0,
};

fn runPpu(ppu: *Container.Ppu, dots: usize) RunPpuData {
    var divider: u2 = 0;
    for (0..dots) |_| {
        ppu.tick(divider);
        divider +%= 1;
    }

    // TODO: not testing timing yet
    return RunPpuData{
        .mode0 = 0,
        .mode1 = 0,
        .mode2 = 0,
        .mode3 = 0,
    };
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
};

fn testPpu(
    comptime name: []const u8,
    container: *Container,
    ppu_flags: PpuFlags,
    bg_viewport: Point2D,
    win_viewport: Point2D,
    oam: []const u8,
    low_tilemap: ?[]const u8,
    high_tilemap: ?[]const u8,
    tile_block_1: ?[]const Tile,
    tile_block_2: ?[]const Tile,
    tile_block_3: ?[]const Tile,
) !void {
    var cpu_mmu = container.get_cpu_mmu();
    var ppu = container.get_ppu();
    var memory = container.get_internal_memory();
    var video = container.get_video_backend();

    ppu.should_panic();

    try memory.setMemory(&vram_array, &wram_array, &hram_array, &oam_array);
    try video.setup(std.testing.allocator);
    defer video.deinit();

    for (0xFE00..0xFEA0) |addr| {
        cpu_mmu.write(@intCast(addr), oam[addr - 0xFE00]);
    }

    if (low_tilemap) |data| {
        for (0x9800..0x9C00) |addr| {
            cpu_mmu.write(@intCast(addr), data[addr - 0x9800]);
        }
    }

    if (high_tilemap) |data| {
        for (0x9C00..0xA000) |addr| {
            cpu_mmu.write(@intCast(addr), data[addr - 0x9C00]);
        }
    }

    if (tile_block_1) |data| {
        for (0x8000..0x8800) |addr| {
            const rel = addr - 0x8000;
            cpu_mmu.write(@intCast(addr), data[rel / 16].data[rel % 16]);
        }
    }

    if (tile_block_2) |data| {
        for (0x8800..0x9000) |addr| {
            const rel = addr - 0x8800;
            cpu_mmu.write(@intCast(addr), data[rel / 16].data[rel % 16]);
        }
    }

    if (tile_block_3) |data| {
        for (0x9000..0x9800) |addr| {
            const rel = addr - 0x9000;
            cpu_mmu.write(@intCast(addr), data[rel / 16].data[rel % 16]);
        }
    }

    cpu_mmu.write(0xFF40, @bitCast(ppu_flags));

    // disable interrupts
    cpu_mmu.write(0xFF41, 0x00);

    cpu_mmu.write(0xFF42, bg_viewport.y);
    cpu_mmu.write(0xFF43, bg_viewport.x);

    cpu_mmu.write(0xFF4A, win_viewport.y);
    cpu_mmu.write(0xFF4B, win_viewport.x);

    // lyc
    cpu_mmu.write(0xFF45, 0x00);

    // identity pallettes
    cpu_mmu.write(0xFF47, 0xE4);
    cpu_mmu.write(0xFF48, 0xE4);
    cpu_mmu.write(0xFF49, 0xE4);

    // TODO: not testing timing yet
    const expected_run_data = RunPpuData{
        .mode0 = 0,
        .mode1 = 0,
        .mode2 = 0,
        .mode3 = 0,
    };

    const run_data = runPpu(ppu, dots_per_frame * 60);

    try std.testing.expectEqual(expected_run_data, run_data);

    const tmp_filename = std.fmt.comptimePrint("/tmp/{s}.gif", .{name});
    const res_filename = std.fmt.comptimePrint("res/{s}.gif", .{name});

    try video.writeToDisk(std.testing.io, tmp_filename);
    try util.expectIdenticalFiles(res_filename, std.testing.io, tmp_filename, std.testing.allocator);
}

test "one tile background" {
    var container = Container.init();

    const ppu = PpuFlags{
        .ppu_enable = true,
        .bg_win_enable = true,
        .bg_win_tile_data_method_unsigned = true,
    };

    // no sprites, but scan still happens, initialize it
    const oam: [0xA0]u8 = @splat(0xFF);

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

    try testPpu(
        "oneTileBackground",
        &container,
        ppu,
        .{},
        .{},
        &oam,
        &low_tilemap,
        null,
        &tile_block_1,
        null,
        null,
    );
}
