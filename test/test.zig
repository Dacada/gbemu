// pub const cpu_extensive = @import("test_cpu_extensive.zig");
// pub const cpu_program = @import("test_cpu_programs.zig");
// pub const serial = @import("test_serial.zig");
// pub const interrupt = @import("test_interrupt.zig");
// pub const channels = @import("test_apu_channels.zig");
// pub const tracks = @import("test_apu_tracks.zig");
// pub const mmu_bus = @import("test_mmu_bus_contention.zig");
pub const graphics = @import("test_graphics.zig");

test {
    @import("std").testing.refAllDecls(@This());
}
