const std = @import("std");
const MemoryFlag = @import("../utils/MemoryFlag.zig");

const This = @This();

const Error = error{ VramTooSmall, WramTooSmall, HramTooSmall, OamTooSmall };

pub const VRAM_SIZE = 0x2000;
pub const WRAM_SIZE = 0x2000;
pub const HRAM_SIZE = 0x7F;
pub const OAM_SIZE = 0xA0;

fn Interface(ram: []const u8) type {
    const ram_init = ram ++ "_init";

    var ram_upper_array: [ram.len * 2]u8 = undefined;
    const ram_upper = comptime std.ascii.upperString(&ram_upper_array, ram);

    const size = @field(This, ram_upper ++ "_SIZE");

    return struct {
        pub fn read(self: *This, addr: u16) struct { MemoryFlag, u8 } {
            if (addr >= size) {
                return .{ .{ .illegal = true }, 0xFF };
            }

            const val = @field(self, ram)[addr];
            const flags = MemoryFlag{ .uninitialized = @field(self, ram_init)[addr] != 0xFF };
            return .{ flags, val };
        }

        pub fn write(self: *This, addr: u16, val: u8) MemoryFlag {
            if (addr >= size) {
                return .{ .illegal = true };
            }

            @field(self, ram)[addr] = val;
            @field(self, ram_init)[addr] = 0xFF;
            return .{};
        }

        pub fn peek(self: *This, addr: u16) u8 {
            if (addr >= size) {
                return 0xFF;
            }

            return @field(self, ram)[addr];
        }

        pub fn poke(self: *This, addr: u16, val: u8) void {
            if (addr >= size) {
                return;
            }
            @field(self, ram)[addr] = val;
        }
    };
}

pub const Vram = Interface("vram");
pub const Wram = Interface("wram");
pub const Hram = Interface("hram");
pub const Oam = Interface("oam");

pub const Forbidden = struct {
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

vram: []u8,
vram_init: []u8,

wram: []u8,
wram_init: []u8,

hram: []u8,
hram_init: []u8,

oam: []u8,
oam_init: []u8,

pub fn init() This {
    return .{
        .vram = &.{},
        .vram_init = &.{},

        .wram = &.{},
        .wram_init = &.{},

        .hram = &.{},
        .hram_init = &.{},

        .oam = &.{},
        .oam_init = &.{},
    };
}

pub fn setMemory(self: *This, vram: []u8, wram: []u8, hram: []u8, oam: []u8) !void {
    if (vram.len < VRAM_SIZE * 2) return Error.VramTooSmall;
    if (wram.len < WRAM_SIZE * 2) return Error.WramTooSmall;
    if (hram.len < HRAM_SIZE * 2) return Error.HramTooSmall;
    if (oam.len < OAM_SIZE * 2) return Error.OamTooSmall;

    self.vram = vram[0..VRAM_SIZE];
    self.vram_init = vram[VRAM_SIZE .. VRAM_SIZE * 2];

    self.wram = wram[0..WRAM_SIZE];
    self.wram_init = wram[WRAM_SIZE .. WRAM_SIZE * 2];

    self.hram = hram[0..HRAM_SIZE];
    self.hram_init = hram[HRAM_SIZE .. HRAM_SIZE * 2];

    self.oam = oam[0..OAM_SIZE];
    self.oam_init = oam[OAM_SIZE .. OAM_SIZE * 2];

    @memset(self.vram, 0x00);
    @memset(self.wram, 0x00);
    @memset(self.hram, 0x00);
    @memset(self.oam, 0x00);

    @memset(self.vram_init, 0x00);
    @memset(self.wram_init, 0x00);
    @memset(self.hram_init, 0x00);
    @memset(self.oam_init, 0x00);
}
