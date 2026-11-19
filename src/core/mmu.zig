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

            if (self.ppu_mmu.ppu_in_mode_2) {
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

            if (self.oam_dma_mmu.bus_state) |state| {
                if (state.hiaddr <= 0x7F or state.hiaddr >= 0xA0) {
                    if (addr <= 0x7FFF or (addr >= 0xA000 and addr <= 0xFDFF)) {
                        if (warn) {
                            switch (val) {
                                .read => logger.warn("Read from address 0x{X:0>4} during OAM DMA operation results in bus-conflicted data", .{addr}),
                                .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during OAM DMA operation is ignored", .{ v, addr }),
                            }
                        }
                        return state.data;
                    }
                }
                if (state.hiaddr >= 0x80 and state.hiaddr <= 0x9F) {
                    if (addr >= 0x8000 and addr <= 0x9FFF) {
                        if (warn) {
                            switch (val) {
                                .read => logger.warn("Read from address 0x{X:0>4} during OAM DMA operation results in bus-conflicted data", .{addr}),
                                .write => |v| logger.warn("Write of 0x{X:0>2} to address 0x{X:0>4} during OAM DMA operation results is ignored", .{ v, addr }),
                            }
                        }
                        return state.data;
                    }
                }
            }

            return null;
        }

        pub fn read(self: *This, addr: u16) u8 {
            if (self.busContention(addr, .{ .read = {} })) |val| {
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
                        logger.warn("Oam read from PPU mode2 results in invalid data", .{});
                    }
                    return .{ 0xFF, 0xFF };
                }

                if (warn) {
                    logger.warn("Oam read from PPU mode3 results in bus-conflicted data", .{});
                }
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
            if (self.oam_dma_mmu.bus_state) |state| {
                if (state.hiaddr >= 0x80 and state.hiaddr <= 0x9F) {
                    // TODO: May corrupt the OAM write? Unclear. Read apparently should go through? Also unclear.
                }
            }

            const flags, const val = InternalMemory_c.Vram.read(addr);

            self.flags = flags;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal read from relative VRAM address 0x{X:0>4}", .{addr});
            }
            if (warn and self.flags.uninitialized) {
                logger.warn("Uninitialized read from relative VRAM address 0x{X:0>4}", .{addr});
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

            vram,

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
                    .end = 0xFFFF,
                    .target = .cart_ram,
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
        },

        pub inline fn init(cart: *Cartridge_c, internal: *InternalMemory_c) This {
            return .{
                .cart = cart,
                .internal = internal,

                .flags = .{},

                .bus_state = null,
            };
        }

        pub fn transferOngoing(self: *This, hiaddr: u8) void {
            self.bus_state = .{
                .hiaddr = hiaddr,
                .data = 0,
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

        pub fn peek(self: *This, addr: u16) u8 {
            _, const ret = Router.dispatch(self, addr, .peek, undefined);
            return ret;
        }

        pub fn poke(self: *This, addr: u16, val: u8) void {
            _ = Router.dispatch(self, addr, .poke, val);
        }

        pub fn read(self: *This, addr: u16) u8 {
            if (self.busContention(addr, .{ .read = {} })) |val| {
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
                return;
            }

            const flags, _ = Router.dispatch(self, addr, .write, val);
            self.flags = flags;

            if (warn and self.flags.illegal) {
                logger.warn("Illegal write of 0x{X:0>2} to address 0x{X:0>4}", .{ val, addr });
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
        pub fn tick(_: anytype, _: u2) void {}
    };

    const WithoutArg = struct {
        pub fn tick(_: anytype) void {}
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

        // Needed for the joystick interface
        pub fn poll(_: anytype) void {}

        pub fn peek(self: anytype, _: u16) u8 {
            return self.lastval;
        }

        pub fn poke(self: anytype, _: u16, val: u8) void {
            self.lastval = val;
        }

        pub fn read(self: anytype, addr: u16) struct { MemoryFlag, u8 } {
            return .{ .{}, self.peek(addr) };
        }

        pub fn write(self: anytype, addr: u16, val: u8) MemoryFlag {
            self.poke(addr, val);
            return .{};
        }

        /// for the ones that need to be ticked
        pub const tick = if (tick_receives_arg) WithArg.tick else WithoutArg.tick;
    };
}

const TestContainer = @import("../dependency_container.zig").Container(.{
    .cartridge = .dummy,
    .ppu = .dummy,
    .mmio = .dummy,
});

test "Mmu: write and read to all mapped memory regions" {
    var container = TestContainer.init();
    var mmu = container.get_mmu();

    for (0..0x10000) |addr| {
        const val = 0xAB;
        mmu.write(@intCast(addr), val);
        const res = mmu.read(@intCast(addr));
        try std.testing.expectEqual(val, res);
        try std.testing.expect(!mmu.flags.illegal);
    }
}
