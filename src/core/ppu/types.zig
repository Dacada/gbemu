pub const Pixel = packed struct(u4) {
    color_idx: u2,
    palette: ObjectAttrs.Palette,
    priority: ObjectAttrs.Priority,
};

pub const ObjectAttrs = packed struct(u8) {
    pub const Palette = enum(u1) {
        obp0 = 0,
        obp1 = 1,
    };

    const Flipped = enum(u1) {
        normal = 0,
        flipped = 1,
    };

    pub const Priority = enum(u1) {
        none = 0,
        bg_window_drawn_over = 1,
    };

    _: u3 = 0b111, // DMG only -- palette for CGB
    __: u1 = 1, // DMG only -- VRAM bank for CGB
    palette: Palette, // DMG only -- Unused on CGB
    xflip: Flipped,
    yflip: Flipped,
    priority: Priority,
};

pub const FetcherType = enum { win_bg, obj };
