const MemoryFlag = @import("utils/MemoryFlag.zig");

pub fn OamDma(Mmu: type) type {
    return struct {
        const This = @This();

        mmu: *Mmu,

        pub fn init(mmu: *Mmu) This {
            return .{ .mmu = mmu };
        }

        // TODO: think dma functionality (tick function and when to call it where)

        // TODO: the one register write that starts the DMA
        pub fn read(_: *This, _: u16) struct { MemoryFlag, u8 } {
            return .{ MemoryFlag{ .illegal = true }, 0xFF };
        }

        pub fn write(_: *This, _: u16, _: u8) MemoryFlag {
            return .{ .illegal = true };
        }

        pub fn peek(_: *This, _: u16) u8 {
            return 0xFF;
        }

        pub fn poke(_: *This, _: u16, _: u8) void {}
    };
}
