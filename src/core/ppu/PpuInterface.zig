const This = @This();

const mmio_register = @import("../utils/mmio_register.zig");
const LCDC = mmio_register.LCDC;
const BGP = mmio_register.BGP;

ppu: *const anyopaque,

mmu_read_oam: *const fn (*const anyopaque, u8) struct { u8, u8 },
mmu_read_vram: *const fn (*const anyopaque, u16) u8,
video_backend_submit: *const fn (*const anyopaque, u2) void,

obj_size: LCDC.ObjSize,

bg_win_enable: bool,
win_enable: bool,

bg_tile_map_area: LCDC.TileMapArea,
win_tile_map_area: LCDC.TileMapArea,

bg_win_tile_data_area: LCDC.TileDataMethod,

bg_viewport: struct {
    x: u8,
    y: u8,
},
win_viewport: struct {
    x: u8,
    y: u8,
},

bg_win_palette: [4]BGP.Color,
obj_palette_1: [4]BGP.Color,
obj_palette_2: [4]BGP.Color,

pub fn init(ppu: anytype) This {
    const PpuPtr = @TypeOf(ppu);
    const Ppu = @typeInfo(PpuPtr).pointer.child;

    const Adapter = struct {
        inline fn restore(ptr: *const anyopaque) PpuPtr {
            return @ptrCast(@alignCast(ptr));
        }

        fn readOam(ptr: *const anyopaque, addr: u8) struct { u8, u8 } {
            return Ppu.Mmu.readOam(restore(ptr).mmu, addr);
        }

        fn readVram(ptr: *const anyopaque, addr: u16) u8 {
            return Ppu.Mmu.readVram(restore(ptr).mmu, addr);
        }

        fn submitPixel(ptr: *const anyopaque, value: u2) void {
            return Ppu.VideoBackend.submit(restore(ptr).video_backend, value);
        }
    };

    return .{
        .ppu = ppu,

        .mmu_read_oam = Adapter.readOam,
        .mmu_read_vram = Adapter.readVram,
        .video_backend_submit = Adapter.submitPixel,

        .obj_size = ppu.obj_size.resolve(null),

        .bg_win_enable = ppu.bg_win_enable.resolve(null),
        .win_enable = ppu.win_enable.resolve(null),

        .bg_win_tile_data_area = ppu.bg_win_tile_data_area.resolve(null),

        .bg_tile_map_area = ppu.bg_tile_map_area.resolve(null),
        .win_tile_map_area = ppu.win_tile_map_area.resolve(null),

        .bg_viewport = .{
            .x = ppu.bg_viewport.x.resolve(null),
            .y = ppu.bg_viewport.y.resolve(null),
        },
        .win_viewport = .{
            .x = ppu.win_viewport.x.resolve(null),
            .y = ppu.win_viewport.y.resolve(null),
        },

        .bg_win_palette = .{
            ppu.bg_win_palette[0].resolve(null),
            ppu.bg_win_palette[1].resolve(null),
            ppu.bg_win_palette[2].resolve(null),
            ppu.bg_win_palette[3].resolve(null),
        },

        .obj_palette_1 = .{
            ppu.obj_palette_1[0].resolve(null),
            ppu.obj_palette_1[1].resolve(null),
            ppu.obj_palette_1[2].resolve(null),
            ppu.obj_palette_1[3].resolve(null),
        },

        .obj_palette_2 = .{
            ppu.obj_palette_2[0].resolve(null),
            ppu.obj_palette_2[1].resolve(null),
            ppu.obj_palette_2[2].resolve(null),
            ppu.obj_palette_2[3].resolve(null),
        },
    };
}

pub fn readOam(self: This, addr: u8) struct { u8, u8 } {
    return self.mmu_read_oam(self.ppu, addr);
}

pub fn readVram(self: This, addr: u16) u8 {
    return self.mmu_read_vram(self.ppu, addr);
}

pub fn submitPixel(self: This, val: u2) void {
    return self.video_backend_submit(self.ppu, val);
}
