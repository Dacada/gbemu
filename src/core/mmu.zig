const std = @import("std");

const MemoryFlag = @import("utils/MemoryFlag.zig");
const router = @import("mmu/router.zig");
const GenericRouter = router.Router;
const GenericRange = router.Range;
const GenericTargetField = router.TargetField;
const PpuMode = @import("utils/mmio_register.zig").STAT.PPUMode;

const logger = std.log.scoped(.mmu);

const InvalidMemory = struct {
    pub fn read(_: anytype, addr: u16) struct { MemoryFlag, u8 } {
        logger.err("invalid memory access, addr: 0x{x}", .{addr});
        return .{ .{ .illegal = true }, 0xFF };
    }

    pub fn write(_: anytype, addr: u16, _: u8) MemoryFlag {
        logger.err("invalid memory access, addr: 0x{x}", .{addr});
        return .{ .illegal = true };
    }

    pub fn peek(_: anytype, addr: u16) u8 {
        logger.err("invalid memory access, addr: 0x{x}", .{addr});
        return 0xFF;
    }

    pub fn poke(_: anytype, addr: u16, _: u8) void {
        logger.err("invalid memory access, addr: 0x{x}", .{addr});
    }
};

pub fn CpuMmu(PpuMmu_c: type, OamDmaMmu_c: type, Cartridge_c: type, InternalMemory_c: type, Mmio_c: type, warn: bool) type {
    return struct {
        const This = @This();

        const Target = enum {
            cart_rom,
            cart_ram,

            vram,
            wram,
            hram,

            oam,
            mmio,

            forbidden,

            invalid,
        };

        const Range = GenericRange(Target);
        const TargetField = GenericTargetField(Target);
        const Router = GenericRouter(
            Target,
            &[_]Range{
                .{
                    .start = 0x0000,
                    .end = 0x7FFF,
                    .target = .cart_rom,
                },
                .{
                    .start = 0x8000,
                    .end = 0x9FFF,
                    .target = .vram,
                },
                .{
                    .start = 0xA000,
                    .end = 0xBFFF,
                    .target = .cart_ram,
                },
                .{
                    .start = 0xC000,
                    .end = 0xDFFF,
                    .target = .wram,
                },
                .{
                    .start = 0xE000,
                    .end = 0xFDFF,
                    .target = .wram,
                },
                .{
                    .start = 0xFE00,
                    .end = 0xFE9F,
                    .target = .oam,
                },
                .{
                    .start = 0xFEA0,
                    .end = 0xFEFF,
                    .target = .forbidden,
                },
                .{
                    .start = 0xFF00,
                    .end = 0xFF7F,
                    .target = .mmio,
                },
                .{
                    .start = 0xFF80,
                    .end = 0xFFFE,
                    .target = .hram,
                },
                .{
                    .start = 0xFFFF,
                    .end = 0xFFFF,
                    .target = .mmio,
                    .offset = 0x80,
                },
            },
            .{
                .addr = undefined,
                .target = .invalid,
            },
            &[_]TargetField{
                .{
                    .target = .cart_rom,
                    .field = "cart",
                    .namespace = Cartridge_c.Rom,
                },
                .{
                    .target = .cart_ram,
                    .field = "cart",
                    .namespace = Cartridge_c.Ram,
                },

                .{
                    .target = .vram,
                    .field = "internal",
                    .namespace = InternalMemory_c.Vram,
                },
                .{
                    .target = .wram,
                    .field = "internal",
                    .namespace = InternalMemory_c.Wram,
                },
                .{
                    .target = .hram,
                    .field = "internal",
                    .namespace = InternalMemory_c.Hram,
                },

                .{
                    .target = .oam,
                    .field = "internal",
                    .namespace = InternalMemory_c.Oam,
                },
                .{
                    .target = .mmio,
                    .field = "mmio",
                    .namespace = Mmio_c,
                },
                .{
                    .target = .forbidden,
                    .field = "internal",
                    .namespace = InternalMemory_c.Forbidden,
                },

                .{
                    .target = .invalid,
                    .field = null,
                    .namespace = InvalidMemory,
                },
            },
        );

        ppu_mmu: *PpuMmu_c,
        oam_dma_mmu: *OamDmaMmu_c,
        cart: *Cartridge_c,
        internal: *InternalMemory_c,
        mmio: *Mmio_c,

        flags: MemoryFlag,

        pub inline fn init(ppu_mmu: *PpuMmu_c, oam_dma_mmu: *OamDmaMmu_c, cart: *Cartridge_c, internal: *InternalMemory_c, mmio: *Mmio_c) This {
            return .{
                .ppu_mmu = ppu_mmu,
                .oam_dma_mmu = oam_dma_mmu,
                .cart = cart,
                .internal = internal,
                .mmio = mmio,

                .flags = .{},
            };
        }

        pub fn peek(self: *This, addr: u16) u8 {
            _, const ret = Router.dispatch(self, addr, .peek, undefined);
            return ret;
        }

        pub fn poke(self: *This, addr: u16, val: u8) void {
            _ = Router.dispatch(self, addr, .poke, val);
        }

        fn busContention(self: *This, addr: u16, val: union(enum) { read: void, write: u8 }) ?u8 {
            if (self.ppu_mmu.ppu_in_mode_3) {
                if (addr >= 0x8000 and addr <= 0x9FFF) {
                    if (warn) {
                        switch (val) {
                            .read => logger.warn("Read from address 0x{X:0>4} during PPU Mode3 operation results in invalid data", .{addr}),
                            .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during PPU Mode3 operation is ignored", .{ v, addr }),
                        }
                    }
                    return 0xFF;
                }
            }

            if (self.ppu_mmu.ppu_in_mode_2 or self.ppu_mmu.ppu_in_mode_3) {
                if (addr >= 0xFE00 and addr <= 0xFE9F) {
                    if (warn) {
                        switch (val) {
                            .read => logger.warn("Read from address 0x{X:0>4} during PPU Mode2 operation results in invalid data", .{addr}),
                            .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during PPU Mode2 operation is ignored", .{ v, addr }),
                        }
                    }
                    return 0xFF;
                }
            }

            // more verbose than needed but this makes behavior clearer
            if (self.oam_dma_mmu.bus_state) |state| {
                const dma_uses_vram_bus = state.hiaddr >= 0x80 and state.hiaddr <= 0x9F;
                const cpu_uses_vram_bus = addr >= 0x8000 and addr <= 0x9FFF;

                const dma_uses_external_bus = (state.hiaddr >= 0x00 and state.hiaddr <= 0x7F) or (state.hiaddr >= 0xA0 and state.hiaddr <= 0xFF);
                const cpu_uses_external_bus = (addr >= 0x0000 and addr <= 0x7FFF) or (addr >= 0xA000 and addr <= 0xFDFF);

                const cpu_uses_oam = addr >= 0xFE00 and addr <= 0xFE9F;

                if (cpu_uses_oam) {
                    if (warn) {
                        switch (val) {
                            .read => logger.warn("Read from address 0x{X:0>4} during OAM DMA operation is blocked", .{addr}),
                            .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during OAM DMA operation is blocked", .{ v, addr }),
                        }
                    }
                    return 0xFF;
                }

                if (cpu_uses_vram_bus) {
                    if (dma_uses_vram_bus) {
                        if (warn) {
                            switch (val) {
                                .read => logger.warn("Read from address 0x{X:0>4} during OAM DMA operation results in DMA-controlled data", .{addr}),
                                .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during OAM DMA operation does not modify memory", .{ v, addr }),
                            }
                        }
                        return state.data;
                    }

                    if (dma_uses_external_bus) {
                        return null;
                    }
                }

                if (cpu_uses_external_bus) {
                    if (dma_uses_external_bus) {
                        if (warn) {
                            switch (val) {
                                .read => logger.warn("Read from address 0x{X:0>4} during OAM DMA operation results in DMA-controlled data", .{addr}),
                                .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during OAM DMA operation does not modify memory", .{ v, addr }),
                            }
                        }
                        return state.data;
                    }

                    if (dma_uses_vram_bus) {
                        return null;
                    }
                }
            }

            return null;
        }

        pub fn read(self: *This, addr: u16) u8 {
            if (self.busContention(addr, .{ .read = {} })) |val| {
                if (warn) {
                    logger.warn("Bus conetntion event when reading from address 0x{X:0>4}", .{addr});
                }
                self.flags = .{ .bus_contention = true };
                return val;
            }

            const flags, const ret = Router.dispatch(self, addr, .read, undefined);
            self.flags = flags;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal read from address 0x{X:0>4}", .{addr});
            }
            if (warn and self.flags.uninitialized) {
                logger.warn("Uninitialized read from address 0x{X:0>4}", .{addr});
            }

            return ret;
        }

        pub fn write(self: *This, addr: u16, val: u8) void {
            if (self.busContention(addr, .{ .write = val }) != null) {
                if (warn) {
                    logger.warn("Bus conetntion event when writing 0x{X:0>2} to address 0x{X:0>4}", .{ val, addr });
                }
                self.flags = .{ .bus_contention = true };
                return;
            }

            const flags, _ = Router.dispatch(self, addr, .write, val);
            self.flags = flags;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal write of 0x{X:0>2} to address 0x{X:0>4}", .{ val, addr });
            }
        }

        pub fn dumpMemory(self: *This, start: u16, buff: []u8) void {
            for (0..buff.len) |i| {
                buff[i] = self.peek(start + @as(u16, @intCast(i)));
            }
        }
    };
}

pub fn PpuMmu(OamDmaMmu_c: type, InternalMemory_c: type, warn: bool) type {
    return struct {
        const This = @This();

        oam_dma_mmu: *OamDmaMmu_c,
        internal_memory: *InternalMemory_c,

        ppu_in_mode_3: bool,
        ppu_in_mode_2: bool,

        flags: MemoryFlag,

        pub inline fn init(oam_dma_mmu: *OamDmaMmu_c, internal_memory: *InternalMemory_c) This {
            return .{
                .oam_dma_mmu = oam_dma_mmu,
                .internal_memory = internal_memory,

                .ppu_in_mode_2 = false,
                .ppu_in_mode_3 = false,

                .flags = .{},
            };
        }

        pub inline fn update(self: *This, mode: PpuMode) void {
            self.ppu_in_mode_2 = mode == .Mode2;
            self.ppu_in_mode_3 = mode == .Mode3;
        }

        pub fn read_oam(self: *This, addr: u8) struct { u8, u8 } {
            if (self.oam_dma_mmu.bus_state) |state| {
                if (self.ppu_in_mode_2) {
                    if (warn) {
                        logger.warn("Bus contention: Oam read from PPU mode2 results in invalid data, relative OAM address 0x{X:0>4} and consecutive", .{addr});
                    }

                    self.flags = .{ .bus_contention = true };
                    return .{ 0xFF, 0xFF };
                }

                if (warn) {
                    logger.warn("Bus contention: Oam read from PPU mode3 results in bus-conflicted data, relative OAM address 0x{X:0>4} and consecutive", .{addr});
                }

                self.flags = .{ .bus_contention = true };
                return .{ state.data, state.data };
            }

            const actual_addr_1: u16 = addr;
            const actual_addr_2 = actual_addr_1 + 1;

            const flags1, const val1 = InternalMemory_c.Oam.read(self.internal_memory, actual_addr_1);
            const flags2, const val2 = InternalMemory_c.Oam.read(self.internal_memory, actual_addr_2);

            if (warn and flags1.illegal) {
                logger.warn("Illegal read from relative OAM address 0x{X:0>4}", .{actual_addr_1});
            }
            if (warn and flags1.uninitialized) {
                logger.warn("Uninitialized read from relative OAM address 0x{X:0>4}", .{actual_addr_1});
            }

            if (warn and flags2.illegal) {
                logger.warn("Illegal read from relative OAM address 0x{X:0>4}", .{actual_addr_2});
            }
            if (warn and flags2.uninitialized) {
                logger.warn("Uninitialized read from relative OAM address 0x{X:0>4}", .{actual_addr_2});
            }

            self.flags.illegal = flags1.illegal or flags2.illegal;
            self.flags.uninitialized = flags1.uninitialized or flags2.uninitialized;

            return .{ val1, val2 };
        }

        pub fn read_vram(self: *This, addr: u16) u8 {
            var has_bus_contention: bool = false;
            if (self.oam_dma_mmu.bus_state) |*state| {
                if (state.hiaddr >= 0x80 and state.hiaddr <= 0x9F) {
                    // it might be that this read influences the address the oam transfer reads from
                    // internet search was inconclusive
                    // so let's implement it why not it'll be funny
                    // NOTE: ASSUMES PPU TICKS BEFORE OAM TRANSFER
                    state.ppu_read_addr = addr + 0x8000;
                    has_bus_contention = true;
                }
            }

            const flags, const val = InternalMemory_c.Vram.read(self.internal_memory, addr);

            self.flags = flags;
            self.flags.bus_contention = has_bus_contention;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal read from relative VRAM address 0x{X:0>4}", .{addr});
            }
            if (warn and self.flags.uninitialized) {
                logger.warn("Uninitialized read from relative VRAM address 0x{X:0>4}", .{addr});
            }
            if (warn and self.flags.bus_contention) {
                logger.warn("Bus contention when reading from relative VRAM address 0x{X:0>4} results in a regular read", .{addr});
            }

            return val;
        }
    };
}

pub fn OamDmaMmu(Cartridge_c: type, InternalMemory_c: type, warn: bool) type {
    return struct {
        const This = @This();

        const Target = enum {
            cart_rom,
            cart_ram,
            cart_oob,

            vram,
            wram,

            invalid,
        };

        const Range = GenericRange(Target);
        const TargetField = GenericTargetField(Target);
        const Router = GenericRouter(
            Target,
            &[_]Range{
                .{
                    .start = 0x0000,
                    .end = 0x7FFF,
                    .target = .cart_rom,
                },
                .{
                    .start = 0x8000,
                    .end = 0x9FFF,
                    .target = .vram,
                },
                .{
                    .start = 0xA000,
                    .end = 0xBFFF,
                    .target = .cart_ram,
                },
                .{
                    .start = 0xC000,
                    .end = 0xDFFF,
                    .target = .wram,
                },
                .{
                    .start = 0xE000,
                    .end = 0xFFFF,
                    .target = .cart_oob,
                },
            },
            .{
                .addr = undefined,
                .target = .invalid,
            },
            &[_]TargetField{
                .{
                    .target = .cart_rom,
                    .field = "cart",
                    .namespace = Cartridge_c.Rom,
                },
                .{
                    .target = .cart_ram,
                    .field = "cart",
                    .namespace = Cartridge_c.Ram,
                },
                .{
                    .target = .cart_oob,
                    .field = "cart",
                    .namespace = Cartridge_c.Oob,
                },

                .{
                    .target = .vram,
                    .field = "internal",
                    .namespace = InternalMemory_c.Vram,
                },
                .{
                    .target = .wram,
                    .field = "internal",
                    .namespace = InternalMemory_c.Wram,
                },

                .{
                    .target = .invalid,
                    .field = null,
                    .namespace = InvalidMemory,
                },
            },
        );

        cart: *Cartridge_c,
        internal: *InternalMemory_c,

        flags: MemoryFlag,

        bus_state: ?struct {
            hiaddr: u8,
            data: u8,
            ppu_read_addr: u16,
        },

        pub inline fn init(cart: *Cartridge_c, internal: *InternalMemory_c) This {
            return .{
                .cart = cart,
                .internal = internal,

                .flags = .{},

                .bus_state = null,
            };
        }

        pub fn transferStart(self: *This, hiaddr: u8) void {
            self.bus_state = .{
                .hiaddr = hiaddr,
                .data = 0,
                .ppu_read_addr = 0,
            };
        }

        pub fn transferUpdate(self: *This, data: u8) void {
            if (self.bus_state) |*state| {
                state.data = data;
            }
        }

        pub fn transferEnd(self: *This) void {
            self.bus_state = null;
        }

        pub fn read(self: *This, in_addr: u16) u8 {
            // NOTE: this depends on the ppu ticking before the OAM transfer
            // if the ppu just read from vram, this conflicts with the oam's read of vram
            // not very clear whether this actually happens, internet search results are sparse
            // but implementing bus conflicts is fun!
            var addr = in_addr;
            var has_bus_contention = false;
            if (in_addr >= 0x8000 and in_addr <= 0x9FFF) {
                if (self.bus_state) |state| {
                    addr = in_addr | state.ppu_read_addr;
                    has_bus_contention = true;
                    if (warn) {
                        logger.warn("Bus contention: Read address corrupted from 0x{X:0>4} to 0x{X:0>4}", .{ in_addr, addr });
                    }
                }
            }

            const flags, const ret = Router.dispatch(self, addr, .read, undefined);
            self.flags = flags;
            self.flags.bus_contention = has_bus_contention;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal read from address 0x{X:0>4}", .{addr});
            }
            if (warn and self.flags.uninitialized) {
                logger.warn("Uninitialized read from address 0x{X:0>4}", .{addr});
            }

            return ret;
        }

        pub fn write_oam(self: *This, addr: u8, val: u8) void {
            const flags = InternalMemory_c.Oam.write(self.internal, addr, val);
            self.flags = flags;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal write to address OAM 0x{X:0>4}", .{addr});
            }
        }
    };
}

pub const MockMmu = struct {
    // TODO: might need to make this non global
    pub var backing_array: [0x10000]u8 = @splat(0x00);

    flags: MemoryFlag = .{},

    pub inline fn peek(_: *MockMmu, addr: u16) u8 {
        return backing_array[addr];
    }

    pub inline fn poke(_: *MockMmu, addr: u16, val: u8) void {
        backing_array[addr] = val;
    }

    pub inline fn read(self: *MockMmu, addr: u16) u8 {
        return self.peek(addr);
    }

    pub inline fn write(self: *MockMmu, addr: u16, val: u8) void {
        return self.poke(addr, val);
    }
};

pub fn Dummy(comptime tick_receives_arg: bool) type {
    const WithArg = struct {
        pub fn tick(self: anytype, _: u2) void {
            self.lastop = .tick;
        }
    };

    const WithoutArg = struct {
        pub fn tick(self: anytype) void {
            self.lastop = .tick;
        }
    };

    return struct {
        const This = @This();

        // adding these so the Dummy has all the fields we expect of one of these things for testing
        pub const Vram = This;
        pub const Oam = This;
        pub const Forbidden = This;
        pub const Rom = This;
        pub const Ram = This;

        lastval: u8 = 0,
        lastaddr: u16 = 0,
        lastop: enum { poll, peek, poke, read, write, tick } = .tick,

        // Needed for the joystick interface
        pub fn poll(self: anytype) void {
            self.lastop = .poll;
        }

        pub fn peek(self: anytype, addr: u16) u8 {
            self.lastop = .peek;
            self.lastaddr = addr;
            return self.lastval;
        }

        pub fn poke(self: anytype, addr: u16, val: u8) void {
            self.lastop = .poke;
            self.lastval = val;
            self.lastaddr = addr;
        }

        pub fn read(self: anytype, addr: u16) struct { MemoryFlag, u8 } {
            self.lastop = .read;
            self.lastaddr = addr;
            return .{ .{}, self.lastval };
        }

        pub fn write(self: anytype, addr: u16, val: u8) MemoryFlag {
            self.lastop = .write;
            self.lastaddr = addr;
            self.lastval = val;
            return .{};
        }

        /// for the ones that need to be ticked
        pub const tick = if (tick_receives_arg) WithArg.tick else WithoutArg.tick;
    };
}

const TestContainer = @import("../dependency_container.zig").Container(.{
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

test "oam dma mmu - read" {
    var container = TestContainer.init();

    var oam_dma_mmu = container.get_oam_dma_mmu();
    const cart = container.get_cartridge();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xABCD);
    const random = prng.random();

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
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, addr - 0x8000, write_val);

        const read_val = oam_dma_mmu.read(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, oam_dma_mmu.flags);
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

test "oam dma mmu - write oam" {
    var container = TestContainer.init();

    var oam_dma_mmu = container.get_oam_dma_mmu();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xABCD);
    const random = prng.random();

    for (0..0xA0) |i| {
        const addr: u8 = @intCast(i);
        const write_val = random.int(u8);

        oam_dma_mmu.write_oam(addr, write_val);

        const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, oam_dma_mmu.flags);
    }
}

test "ppu mmu - read vram/oam" {
    var container = TestContainer.init();

    var ppu_mmu = container.get_ppu_mmu();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

    var prng = std.Random.DefaultPrng.init(0xABCD);
    const random = prng.random();

    for (0..0x2000) |i| {
        const addr: u16 = @intCast(i);
        const write_val = random.int(u8);
        TestContainer.InternalMemory.Vram.poke(internal_memory, addr, write_val);

        const read_val = ppu_mmu.read_vram(addr);

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, ppu_mmu.flags);
    }

    var addr: u8 = 0;
    while (addr < 0xA0) : (addr += 2) {
        const write_val_1 = random.int(u8);
        const write_val_2 = random.int(u8);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr, write_val_1);
        TestContainer.InternalMemory.Oam.poke(internal_memory, addr + 1, write_val_2);

        const read_val_1, const read_val_2 = ppu_mmu.read_oam(addr);

        try std.testing.expectEqual(write_val_1, read_val_1);
        try std.testing.expectEqual(write_val_2, read_val_2);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, ppu_mmu.flags);
    }
}

test "cpu mmu - read" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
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

        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{ .uninitialized = true }, cpu_mmu.flags);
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

test "cpu mmu - write" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();
    const cart = container.get_cartridge();
    const mmio = container.get_mmio();
    const internal_memory = container.get_internal_memory();

    try initMockMemory(internal_memory);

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
        const write_val = random.int(u8);

        cpu_mmu.write(addr, write_val);

        const read_val = TestContainer.InternalMemory.Oam.peek(internal_memory, addr - 0xFE00);
        try std.testing.expectEqual(write_val, read_val);
        try std.testing.expectEqual(MemoryFlag{}, cpu_mmu.flags);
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

test "cpu mmu - wram mirror" {
    var container = TestContainer.init();

    var cpu_mmu = container.get_cpu_mmu();

    try initMockMemory(container.get_internal_memory());

    var prng = std.Random.DefaultPrng.init(0xCACA);
    const random = prng.random();

    for (0xE000..0xFE00) |i| {
        const echo_addr: u16 = @intCast(i);
        const wram_addr = echo_addr - 0x2000;

        // write to echo, read from wram
        {
            const write_val = random.int(u8);
            cpu_mmu.write(echo_addr, write_val);
            const read_val = cpu_mmu.read(wram_addr);
            try std.testing.expectEqual(write_val, read_val);
        }

        // write to wram, read from echo
        {
            const write_val = random.int(u8);
            cpu_mmu.write(wram_addr, write_val);
            const read_val = cpu_mmu.read(echo_addr);
            try std.testing.expectEqual(write_val, read_val);
        }
    }
}
