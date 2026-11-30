const std = @import("std");
const lib = @import("lib");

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

var vram: [Container.InternalMemory.VRAM_SIZE * 2]u8 = undefined;
var wram: [Container.InternalMemory.WRAM_SIZE * 2]u8 = undefined;
var hram: [Container.InternalMemory.HRAM_SIZE * 2]u8 = undefined;
var oam: [Container.InternalMemory.OAM_SIZE * 2]u8 = undefined;

const dots_per_line = 456;
const dots_per_frame = 70224;

test "one tile background" {
    var container = Container.init();

    var cpu_mmu = container.get_cpu_mmu();
    var ppu = container.get_ppu();
    var memory = container.get_internal_memory();
    var video = container.get_video_backend();

    ppu.should_panic();

    try memory.setMemory(&vram, &wram, &hram, &oam);
    try video.setup(std.testing.allocator);
    defer video.deinit();

    // initialize all of oam for scan to work
    for (0xFE00..0xFEA0) |addr| {
        cpu_mmu.write(@intCast(addr), 0xFF);
    }

    // enable ppu
    // enable bg
    // all else disabled
    // all flags defaults
    cpu_mmu.write(0xFF40, 0x91);

    // disable interrupts
    cpu_mmu.write(0xFF41, 0x00);

    // bg viewport 0,0
    cpu_mmu.write(0xFF42, 0x00);
    cpu_mmu.write(0xFF43, 0x00);

    // win viewport 0,0
    cpu_mmu.write(0xFF4A, 0x00);
    cpu_mmu.write(0xFF4B, 0x00);

    // lyc
    cpu_mmu.write(0xFF45, 0x00);

    // identity pallettes
    cpu_mmu.write(0xFF47, 0xE4);
    cpu_mmu.write(0xFF48, 0xE4);
    cpu_mmu.write(0xFF49, 0xE4);

    // bg tile map all tile 0
    for (0x9800..0x9C00) |addr| {
        cpu_mmu.write(@intCast(addr), 0);
    }

    // set tile 0 to a recognizable pattern
    {
        var addr: u16 = 0x8000;
        while (addr <= 0x800E) : (addr += 2) {
            cpu_mmu.write(addr, 0x55);
            cpu_mmu.write(addr + 1, 0x33);
        }
    }

    // TODO: not testing timing yet
    const expected_run_data = RunPpuData{
        .mode0 = 0,
        .mode1 = 0,
        .mode2 = 0,
        .mode3 = 0,
    };

    const run_data = runPpu(ppu, dots_per_frame * 60);

    try std.testing.expectEqual(expected_run_data, run_data);

    try video.writeToDisk(std.testing.io, "/tmp/oneTileBackground.gif");
}
