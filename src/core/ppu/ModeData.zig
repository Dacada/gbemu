const ScannedOamEntry = @import("ScannedOamEntry.zig");

ly: u8 = 0,

window_line_counter: u8 = 0,
scanline_duration: u16 = 0,

wy_eq_ly: bool = false,

objects_for_this_scanline: [10]ScannedOamEntry = undefined,
objects_fetched_this_scanline: [10]bool = undefined,
total_objects_for_this_scanline: u8 = 0,
