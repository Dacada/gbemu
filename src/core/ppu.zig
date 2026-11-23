const std = @import("std");

const MemoryFlag = @import("utils/MemoryFlag.zig");
const TrackedValue = @import("utils/tracked_value.zig").TrackedValue;
const InterruptKind = @import("interrupt.zig").InterruptKind;
const PpuMode = @import("ppu/mode.zig").Mode;
const ScannedOamEntry = @import("ppu/ScannedOamEntry.zig");

const mmio_register = @import("utils/mmio_register.zig");
const LCDC = mmio_register.LCDC;
const STAT = mmio_register.STAT;
const BGP = mmio_register.BGP;
const OBP0 = mmio_register.OBP0;
const OBP1 = mmio_register.OBP1;

const logger = std.log.scoped(.ppu);

const IntSelect = struct {
    mode0: bool,
    mode1: bool,
    mode2: bool,
    lyc: bool,
};

pub fn Ppu(VideoBackend: type, Interrupt: type, Mmu: type, warn: bool) type {
    return PpuInner(VideoBackend, Interrupt, Mmu, warn, PpuMode);
}

fn PpuInner(VideoBackend: type, Interrupt: type, Mmu: type, warn: bool, c_PpuMode: fn (type) type) type {
    return struct {
        const This = @This();
        const Mode = c_PpuMode(This);

        enabled: TrackedValue(bool),

        bg_tile_map_area: TrackedValue(LCDC.TileMapArea),
        window_tile_map_area: TrackedValue(LCDC.TileMapArea),
        bg_window_tile_data_area: TrackedValue(LCDC.TileDataMethod),
        obj_size: TrackedValue(LCDC.ObjSize),

        window_enable: TrackedValue(bool),
        obj_enable: TrackedValue(bool),
        bg_window_enable: TrackedValue(bool), // DMG ONLY -- CGB instead does something with priority

        int_select: struct {
            mode0: TrackedValue(bool),
            mode1: TrackedValue(bool),
            mode2: TrackedValue(bool),
            lyc: TrackedValue(bool),

            fn as_values(self: @This(), flag: ?*MemoryFlag) IntSelect {
                return .{
                    .mode0 = self.mode0.resolve(flag),
                    .mode1 = self.mode1.resolve(flag),
                    .mode2 = self.mode2.resolve(flag),
                    .lyc = self.lyc.resolve(flag),
                };
            }
        },

        bg_viewport: struct {
            x: TrackedValue(u8),
            y: TrackedValue(u8),
        },
        win_viewport: struct {
            x: TrackedValue(u8),
            y: TrackedValue(u8),
        },

        lyc: TrackedValue(u8),

        bg_win_palette: [4]TrackedValue(BGP.Color),
        obj_palette_1: [4]TrackedValue(BGP.Color),
        obj_palette_2: [4]TrackedValue(BGP.Color),

        mode: Mode,

        must_write_to_stat_next_mcycle: ?u8,

        video_backend: *VideoBackend,
        interrupt: *Interrupt,
        mmu: *Mmu,

        pub fn init(video_backend: *VideoBackend, interrupt: *Interrupt, mmu: *Mmu) This {
            return This{
                .enabled = .init(false),

                .bg_tile_map_area = .init(.addr_9C00_to_9FFF),
                .window_tile_map_area = .init(.addr_9C00_to_9FFF),
                .bg_window_tile_data_area = .init(.method_8800),
                .obj_size = .init(.size_8x16),

                .window_enable = .init(false),
                .obj_enable = .init(false),
                .bg_window_enable = .init(false),

                .int_select = .{
                    .mode0 = .init(true),
                    .mode1 = .init(false),
                    .mode2 = .init(true),
                    .lyc = .init(false),
                },

                .bg_viewport = .{
                    .x = .init(0xAA),
                    .y = .init(0xAA),
                },
                .win_viewport = .{
                    .x = .init(0xAA),
                    .y = .init(0xAA),
                },

                .lyc = .init(0xAA),

                .bg_win_palette = .{
                    .init(.white),
                    .init(.black),
                    .init(.white),
                    .init(.black),
                },
                .obj_palette_1 = .{
                    .init(.white),
                    .init(.black),
                    .init(.white),
                    .init(.black),
                },
                .obj_palette_2 = .{
                    .init(.white),
                    .init(.black),
                    .init(.white),
                    .init(.black),
                },

                .mode = .init(),

                .must_write_to_stat_next_mcycle = null,

                .video_backend = video_backend,
                .interrupt = interrupt,
                .mmu = mmu,
            };
        }

        pub fn tick(self: *This, m_cycle_tick: u2) void {
            if (m_cycle_tick == 0) {
                if (self.must_write_to_stat_next_mcycle) |val| {
                    _ = self.write(0x1, val);
                    self.must_write_to_stat_next_mcycle = null;
                }
            }

            if (!self.enabled.resolve(null)) {
                return;
            }

            const prev_ly = self.mode.data.ly;
            const prev_mode = self.mode.tag();

            self.mode.tick(self);

            if (prev_ly != self.mode.data.ly or prev_mode != self.mode.tag()) {
                self.checkTriggerInterrupt(self.int_select.as_values(null), prev_mode, prev_ly, self.lyc.resolve(null), null);
            }
        }

        fn inner_read(self: *This, addr: u16) struct { MemoryFlag, u8 } {
            var flag: MemoryFlag = .{};
            const val: u8 = switch (addr) {
                0x00 => @bitCast(LCDC{
                    .bg_tile_map_area = self.bg_tile_map_area.resolve(&flag),
                    .bg_window_enable = self.bg_window_enable.resolve(&flag),
                    .bg_window_tile_data_area = self.bg_window_tile_data_area.resolve(&flag),
                    .obj_enable = self.obj_enable.resolve(&flag),
                    .obj_size = self.obj_size.resolve(&flag),
                    .ppu_enable = self.enabled.resolve(&flag),
                    .window_enable = self.window_enable.resolve(&flag),
                    .window_tile_map_area = self.window_tile_map_area.resolve(&flag),
                }),
                0x01 => @bitCast(STAT{
                    .ppu_mode = self.mode.tag(),
                    .lyc_eq_ly = self.lyc.resolve(&flag) == self.mode.data.ly,
                    .mode_0_int_select = self.int_select.mode0.resolve(&flag),
                    .mode_1_int_select = self.int_select.mode1.resolve(&flag),
                    .mode_2_int_select = self.int_select.mode2.resolve(&flag),
                    .lyc_int_select = self.int_select.lyc.resolve(&flag),
                }),
                0x02 => self.bg_viewport.y.resolve(&flag),
                0x03 => self.bg_viewport.x.resolve(&flag),
                0x04 => self.mode.data.ly,
                0x05 => self.lyc.resolve(&flag),
                0x06 => unreachable, // should be routed to separate oam dma entity
                0x07 => @bitCast(BGP{ // DMG ONLY -- CGB takes its palettes from elsewhere
                    .id0 = self.bg_win_palette[0].resolve(&flag),
                    .id1 = self.bg_win_palette[1].resolve(&flag),
                    .id2 = self.bg_win_palette[2].resolve(&flag),
                    .id3 = self.bg_win_palette[3].resolve(&flag),
                }),
                0x08 => @bitCast(OBP0{ // DMG ONLY -- CGB takes its palettes from elsewhere
                    .id0 = self.obj_palette_1[0].resolve(&flag),
                    .id1 = self.obj_palette_1[1].resolve(&flag),
                    .id2 = self.obj_palette_1[2].resolve(&flag),
                    .id3 = self.obj_palette_1[3].resolve(&flag),
                }),
                0x09 => @bitCast(OBP1{ // DMG ONLY -- CGB takes its palettes from elsewhere
                    .id0 = self.obj_palette_2[0].resolve(&flag),
                    .id1 = self.obj_palette_2[1].resolve(&flag),
                    .id2 = self.obj_palette_2[2].resolve(&flag),
                    .id3 = self.obj_palette_2[3].resolve(&flag),
                }),
                0x0A => self.win_viewport.y.resolve(&flag),
                0x0B => self.win_viewport.x.resolve(&flag),
                else => unreachable,
            };

            return .{ flag, val };
        }

        fn inner_write(self: *This, addr: u16, val: u8, real: bool) void {
            switch (addr) {
                0x00 => {
                    const reg: LCDC = @bitCast(val);
                    self.bg_tile_map_area.set(reg.bg_tile_map_area, real);
                    self.bg_window_enable.set(reg.bg_window_enable, real);
                    self.bg_window_tile_data_area.set(reg.bg_window_tile_data_area, real);
                    self.obj_enable.set(reg.obj_enable, real);
                    self.obj_size.set(reg.obj_size, real);
                    self.enabled.set(reg.ppu_enable, real);
                    self.window_enable.set(reg.window_enable, real);
                    self.window_tile_map_area.set(reg.window_tile_map_area, real);
                },
                0x01 => {
                    const reg: STAT = @bitCast(val);
                    self.int_select.mode0.set(reg.mode_0_int_select, real);
                    self.int_select.mode1.set(reg.mode_1_int_select, real);
                    self.int_select.mode2.set(reg.mode_2_int_select, real);
                    self.int_select.lyc.set(reg.lyc_int_select, real);
                },
                0x02 => self.bg_viewport.y.set(val, real),
                0x03 => self.bg_viewport.x.set(val, real),
                0x04 => self.mode.data.ly = val, // allowed for debugging, write() should forbid it directly
                0x05 => self.lyc.set(val, real),
                0x06 => unreachable, // should be routed to separate oam dma entity
                0x07 => {
                    const reg: BGP = @bitCast(val);
                    self.bg_win_palette[0].set(reg.id0, real);
                    self.bg_win_palette[1].set(reg.id1, real);
                    self.bg_win_palette[2].set(reg.id2, real);
                    self.bg_win_palette[3].set(reg.id3, real);
                },
                0x08 => {
                    const reg: OBP0 = @bitCast(val);
                    self.obj_palette_1[0].set(reg.id0, real);
                    self.obj_palette_1[1].set(reg.id1, real);
                    self.obj_palette_1[2].set(reg.id2, real);
                    self.obj_palette_1[3].set(reg.id3, real);
                },
                0x09 => {
                    const reg: OBP1 = @bitCast(val);
                    self.obj_palette_2[0].set(reg.id0, real);
                    self.obj_palette_2[1].set(reg.id1, real);
                    self.obj_palette_2[2].set(reg.id2, real);
                    self.obj_palette_2[3].set(reg.id3, real);
                },
                0x0A => self.win_viewport.y.set(val, real),
                0x0B => self.win_viewport.x.set(val, real),
                else => unreachable,
            }
        }

        pub fn peek(self: *This, addr: u16) u8 {
            return self.inner_read(addr).@"1";
        }

        pub fn poke(self: *This, addr: u16, val: u8) void {
            return self.inner_write(addr, val, false);
        }

        pub fn read(self: *This, addr: u16) struct { MemoryFlag, u8 } {
            return self.inner_read(addr);
        }

        pub fn write(self: *This, addr: u16, in_val: u8) MemoryFlag {
            var flag: MemoryFlag = .{};
            var val = in_val;

            if (addr == 0x00 and val & 0x80 == 0) {
                if (self.enabled.resolve(&flag) and self.mode.tag() != .Mode1) {
                    if (warn) {
                        logger.warn("ppu turned off outside of mode 1 (vblank) will damage the hardware", .{});
                    }
                    flag.illegal = true;
                }
                self.poweroff();
            }

            if (addr == 0x01) {
                // DMG ONLY -- Hardware bug, from pandocs:
                // A hardware quirk in the monochrome Game Boy makes the LCD interrupt sometimes trigger when writing to
                // STAT (including writing $00) during OAM scan, HBlank, VBlank, or LY=LYC. It behaves as if $FF were
                // written for one M-cycle, and then the written value were written the next M-cycle.
                if (self.must_write_to_stat_next_mcycle == null and (self.mode.tag() != .Mode3 or self.mode.data.ly == self.lyc.resolve(&flag))) {
                    self.must_write_to_stat_next_mcycle = val;
                    val = 0xFF;
                }
            }

            const prev_int_select = self.int_select.as_values(&flag);
            const prev_lyc = self.lyc.resolve(&flag);

            if (addr == 0x04) {
                flag.illegal = true;
            } else {
                self.inner_write(addr, val, true);
            }

            if (addr == 0x01 or addr == 0x05) {
                self.checkTriggerInterrupt(prev_int_select, self.mode.tag(), self.mode.data.ly, prev_lyc, &flag);
            }

            return flag;
        }

        fn checkTriggerInterrupt(
            self: *This,
            prev_int_select: IntSelect,
            prev_mode: STAT.PPUMode,
            prev_ly: u8,
            prev_lyc: u8,
            flag: ?*MemoryFlag,
        ) void {
            if (!self.enabled.resolve(flag)) {
                return;
            }

            const before = This.getInterruptState(prev_int_select, prev_mode, prev_ly == prev_lyc);
            const after = This.getInterruptState(self.int_select.as_values(flag), self.mode.tag(), self.mode.data.ly == self.lyc.resolve(flag));

            if (!before and after) {
                self.interrupt.request(InterruptKind.ppu);
            }
        }

        fn getInterruptState(int_select: IntSelect, mode: STAT.PPUMode, ly_eq_lyc: bool) bool {
            return (int_select.mode0 and mode == .Mode0) or
                (int_select.mode1 and mode == .Mode1) or
                (int_select.mode2 and mode == .Mode2) or
                (int_select.lyc and ly_eq_lyc);
        }

        fn poweroff(self: *This) void {
            self.video_backend.poweroff();
            self.enabled.set(false, true);
            self.mode.reset();
        }
    };
}

// fn TestPpuMode(c_Ppu: type) type {
//     return struct {};
// }

// const TestContainer = @import("../dependency_container.zig").Container(.{
//     .video_backend = .nil,
//     .interrupt = .mock,
//     .ppu_mmu = .mock,
// });

// const TestPpu = PpuInner(TestContainer.VideoBackend, TestContainer.Interrupt, TestContainer.PpuMmu, false, TestPpuMode);

// test "something" {
//     var container = TestContainer.init();
//     var ppu = TestPpu.init(container.get_video_backend(), container.get_interrupt(), container.get_ppu_mmu());
// }
