const std = @import("std");
const lib = @import("lib");

const MemoryFlag = lib.core.MemoryFlag;

const TestContainer = lib.Container(.{
    .cartridge = .mock,
    .mmio = .dummy,
    .oam_dma_mmu = .real_nowarn,
    .ppu_mmu = .real_nowarn,
    .cpu_mmu = .real_nowarn,
});

var mock_vram: [TestContainer.InternalMemory.VRAM_SIZE * 2]u8 = undefined;
var mock_wram: [TestContainer.InternalMemory.WRAM_SIZE * 2]u8 = undefined;
var mock_hram: [TestContainer.InternalMemory.HRAM_SIZE * 2]u8 = undefined;
var mock_oam: [TestContainer.InternalMemory.OAM_SIZE * 2]u8 = undefined;

fn initMockMemory(mem: *TestContainer.InternalMemory) !void {
    try mem.setMemory(&mock_vram, &mock_wram, &mock_hram, &mock_oam);
}

test "oam dma mmu - read - corrupted address" {
    var container = TestContainer.init();

    var oam_dma_mmu = container.get_oam_dma_mmu();
    const cart = container.get_cartridge();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xABCD);
    const random = prng.random();

    const ppu_reading_vram_addr = 0x93C6;
    oam_dma_mmu.transferStart(0x80);
    oam_dma_mmu.bus_state.?.ppu_read_addr = ppu_reading_vram_addr;

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Rom.poke(cart, addr, write_val);

        const read_val = oam_dma_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, oam_dma_mmu.flags);
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);
        const corrupted_addr = addr | ppu_reading_vram_addr;
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, corrupted_addr - 0x8000, write_val);

        const read_val = oam_dma_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true, .uninitialized = true }, oam_dma_mmu.flags);
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, write_val);

        const read_val = oam_dma_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, oam_dma_mmu.flags);
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, write_val);

        const read_val = oam_dma_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, oam_dma_mmu.flags);
    }

    for (0xE000..0x10000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Oob.poke(cart, addr - 0xE000, write_val);

        const read_val = oam_dma_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .illegal = true }, oam_dma_mmu.flags);
    }
}

test "ppu mmu - corrupts oam vram read" {
    var container = TestContainer.init();

    var oam_dma_mmu = container.get_oam_dma_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    oam_dma_mmu.transferStart(0x85);
    _ = ppu_mmu.read_vram(0x1234);

    try std.testing.expectEqual(0x9234, oam_dma_mmu.bus_state.?.ppu_read_addr);
}

test "ppu mmu - read oam - dma in mode2" {
    var container = TestContainer.init();

    var oam_dma_mmu = container.get_oam_dma_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    oam_dma_mmu.transferStart(0x00);
    ppu_mmu.update(.Mode2);

    var addr: u8 = 0;
    while (addr < 0xA0) : (addr += 2) {
        const write_val_1 = 0x00;
        const write_val_2 = 0x00;
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr, write_val_1);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr + 1, write_val_2);

        const read_val_1, const read_val_2 = ppu_mmu.read_oam(addr);

        try std.testing.expectEqual(0xFF, read_val_1);
        try std.testing.expectEqual(0xFF, read_val_2);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, ppu_mmu.flags);
    }
}

test "ppu mmu - read oam - dma in mode3" {
    var container = TestContainer.init();

    var oam_dma_mmu = container.get_oam_dma_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xABCD);
    const random = prng.random();

    oam_dma_mmu.transferStart(0x00);
    ppu_mmu.update(.Mode3);

    var addr: u8 = 0;
    while (addr < 0xA0) : (addr += 2) {
        const oam_byte = random.int(u8);
        oam_dma_mmu.transferUpdate(oam_byte);

        const write_val_1 = 0x00;
        const write_val_2 = 0x00;
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr, write_val_1);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr + 1, write_val_2);

        const read_val_1, const read_val_2 = ppu_mmu.read_oam(addr);

        try std.testing.expectEqual(oam_byte, read_val_1);
        try std.testing.expectEqual(oam_byte, read_val_2);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, ppu_mmu.flags);
    }
}

test "cpu mmu - read - bus contention - ppu in mode3" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    ppu_mmu.update(.Mode3);

    var prng = std.Random.DefaultPrng.init(0xA0A0);
    const random = prng.random();

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Rom.poke(cart, addr, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(0xFF, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    for (0xE000..0xFE00) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    for (0xFE00..0xFEA0) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(0xFF, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
    }

    for (0xFEA0..0xFF00) |i| {
        const addr: u16 = @intCast(i);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(0xFF, read_val);
        try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
    }

    for (0xFF00..0xFF80) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        mmio.lastval = write_val;

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
        try std.testing.expectEqual(.read, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xFF80..0xFFFF) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    {
        const write_val = random.int(u8);
        mmio.lastval = write_val;

        const read_val = cpu_mmu.read(0xFFFF);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(0x80, mmio.lastaddr);
        try std.testing.expectEqual(.read, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }
}

test "cpu mmu - write - bus contention - ppu in mode3" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    ppu_mmu.update(.Mode3);

    var prng = std.Random.DefaultPrng.init(0xA0A0);
    const random = prng.random();

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, prev_val);

        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
        try std.testing.expectEqual(prev_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xE000..0xFE00) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xFE00..0xFEA0) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
        try std.testing.expectEqual(prev_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
    }

    for (0xFEA0..0xFF00) |i| {
        const addr: u16 = @intCast(i);

        cpu_mmu.write(addr, 0xAB);

        try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
    }

    for (0xFF00..0xFF80) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        try std.testing.expectEqual(write_val, mmio.lastval);
        try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
        try std.testing.expectEqual(.write, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xFF80..0xFFFF) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    {
        const write_val = random.int(u8);

        cpu_mmu.write(0xFFFF, write_val);

        try std.testing.expectEqual(write_val, mmio.lastval);
        try std.testing.expectEqual(0x80, mmio.lastaddr);
        try std.testing.expectEqual(.write, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }
}

test "cpu mmu - read - bus contention - ppu in mode2" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    ppu_mmu.update(.Mode2);

    var prng = std.Random.DefaultPrng.init(0xA0A0);
    const random = prng.random();

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Rom.poke(cart, addr, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    for (0xE000..0xFE00) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    for (0xFE00..0xFEA0) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(0xFF, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
    }

    for (0xFEA0..0xFF00) |i| {
        const addr: u16 = @intCast(i);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(0xFF, read_val);
        try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
    }

    for (0xFF00..0xFF80) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        mmio.lastval = write_val;

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
        try std.testing.expectEqual(.read, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xFF80..0xFFFF) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, write_val);

        const read_val = cpu_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
    }

    {
        const write_val = random.int(u8);
        mmio.lastval = write_val;

        const read_val = cpu_mmu.read(0xFFFF);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(0x80, mmio.lastaddr);
        try std.testing.expectEqual(.read, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }
}

test "cpu mmu - write - bus contention - ppu in mode2" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    var ppu_mmu = container.get_ppu_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    ppu_mmu.update(.Mode2);

    var prng = std.Random.DefaultPrng.init(0xA0A0);
    const random = prng.random();

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xE000..0xFE00) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xFE00..0xFEA0) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
        try std.testing.expectEqual(prev_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
    }

    for (0xFEA0..0xFF00) |i| {
        const addr: u16 = @intCast(i);

        cpu_mmu.write(addr, 0xAB);

        try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
    }

    for (0xFF00..0xFF80) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        try std.testing.expectEqual(write_val, mmio.lastval);
        try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
        try std.testing.expectEqual(.write, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    for (0xFF80..0xFFFF) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }

    {
        const write_val = random.int(u8);

        cpu_mmu.write(0xFFFF, write_val);

        try std.testing.expectEqual(write_val, mmio.lastval);
        try std.testing.expectEqual(0x80, mmio.lastaddr);
        try std.testing.expectEqual(.write, mmio.lastop);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
    }
}

test "cpu mmu - read - bus contention - oam dma" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    var oam_dma_mmu = container.get_oam_dma_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xA0A0);
    const random = prng.random();

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Rom.poke(cart, addr, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xE000..0xFE00) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(oam_dma_bus_byte, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xFE00..0xFEA0) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xFEA0..0xFF00) |i| {
        const addr: u16 = @intCast(i);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(0xFF, read_val);
            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }
    }

    for (0xFF00..0xFF80) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        mmio.lastval = write_val;

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }
    }

    for (0xFF80..0xFFFF) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, write_val);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(addr);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
        }
    }

    {
        const write_val = random.int(u8);
        mmio.lastval = write_val;

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(0xFFFF);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(0xFFFF);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(0xFFFF);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(0xFFFF);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const read_val = cpu_mmu.read(0xFFFF);

            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.read, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }
    }
}

test "cpu mmu - write - bus contention - oam dma" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    var oam_dma_mmu = container.get_oam_dma_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xA0A0);
    const random = prng.random();

    for (0..0x8000) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.Cartridge.Rom.poke(cart, addr, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.Cartridge.Rom.poke(cart, addr, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.Cartridge.Rom.poke(cart, addr, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.Cartridge.Rom.poke(cart, addr, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.Cartridge.Rom.poke(cart, addr, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Rom.peek(cart, addr);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0x8000..0xA000) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Vram.peek(internal_memory, addr - 0x8000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }
    }

    for (0xA000..0xC000) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.Cartridge.Ram.poke(cart, addr - 0xA000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.Cartridge.Ram.peek(cart, addr - 0xA000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xC000..0xE000) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xC000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xC000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xE000..0xFE00) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.InternalMemory.Wram.poke(internal_memory, addr - 0xE000, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Wram.peek(internal_memory, addr - 0xE000);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xFE00..0xFEA0) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.InternalMemory.Oam.poke(internal_memory, addr - 0xFE00, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
            try std.testing.expectEqual(prev_val, read_val);
            try std.testing.expectEqual(MemoryFlag{ .bus_contention = true }, cpu_mmu.flags);
        }
    }

    for (0xFEA0..0xFF00) |i| {
        const addr: u16 = @intCast(i);

        for (0..0x80) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            cpu_mmu.write(addr, 0xAB);

            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            cpu_mmu.write(addr, 0xAB);

            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            cpu_mmu.write(addr, 0xAB);

            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            cpu_mmu.write(addr, 0xAB);

            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            cpu_mmu.write(addr, 0xAB);

            try std.testing.expectEqual(MemoryFlag{ .illegal = true }, cpu_mmu.flags);
        }
    }

    for (0xFF00..0xFF80) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(addr - 0xFF00, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }
    }

    for (0xFF80..0xFFFF) |i| {
        const addr: u16 = @intCast(i);

        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            TestContainer.InternalMemory.Hram.poke(internal_memory, addr - 0xFF80, prev_val);

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(addr, write_val);

            const read_val = TestContainer.InternalMemory.Hram.peek(internal_memory, addr - 0xFF80);
            try std.testing.expectEqual(write_val, read_val);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }
    }

    {
        const prev_val = random.int(u8);

        for (0..0x80) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(0xFFFF, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0x80..0xA0) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(0xFFFF, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xA0..0xC0) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(0xFFFF, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xC0..0xE0) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(0xFFFF, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }

        for (0xE0..0x100) |j| {
            mmio.lastval = prev_val;

            const oam_dma_addr: u8 = @intCast(j);

            const oam_dma_bus_byte = random.int(u8);
            oam_dma_mmu.transferEnd();
            oam_dma_mmu.transferStart(oam_dma_addr);
            oam_dma_mmu.transferUpdate(oam_dma_bus_byte);

            const write_val = random.int(u8);
            cpu_mmu.write(0xFFFF, write_val);

            try std.testing.expectEqual(write_val, mmio.lastval);
            try std.testing.expectEqual(0x80, mmio.lastaddr);
            try std.testing.expectEqual(.write, mmio.lastop);
            try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
        }
    }
}
