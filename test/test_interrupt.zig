const std = @import("std");
const lib = @import("lib");

const Container = lib.Container(.{
    .cpu = .real_nowarn,
    .cpu_mmu = .mock,
    .debugger = .mock,
});
const InterruptKind = lib.core.InterruptKind;
const Cpu = Container.Cpu;
const Mmu = Container.CpuMmu;

fn runInstructions(cpu: *Cpu, num: usize) !void {
    for (0..num) |_| {
        cpu.tick();
        try std.testing.expect(!cpu.flags.breakpoint);
        while (!cpu.isInstructionBoundary()) {
            cpu.tick();
            try std.testing.expect(!cpu.flags.breakpoint);
        }
    }
    try std.testing.expect(cpu.isInstructionBoundary());
}

fn testInterrupt(target: InterruptKind, targetAddr: u16) !void {
    {
        const program = "loop: jp loop";

        const assembled1 = try lib.tools.assembler.translate(program, std.testing.allocator, 0x100, null);
        defer std.testing.allocator.free(assembled1);

        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0x100 .. 0x100 + assembled1.len], assembled1);

        const assembled2 = try lib.tools.assembler.translate(program, std.testing.allocator, targetAddr, null);
        defer std.testing.allocator.free(assembled2);

        @memcpy(Mmu.backing_array[targetAddr .. targetAddr + assembled2.len], assembled2);
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();
    var mmu = container.get_cpu_mmu();

    cpu.reg.pc = 0x100;
    cpu.reg.sp.setAll(0xFFFE);
    intr.@"if".set(target.asMask(), true);

    // When IME is disabled and IE is disabled, interrupt is not serviced
    cpu.reg.ime = 0;
    intr.ie.set(~target.asMask(), true);
    try runInstructions(cpu, 100);
    try std.testing.expectEqual(0x101, cpu.reg.pc);

    // When IME is enabled and IE is disabled, interrupt is not serviced
    cpu.reg.ime = 1;
    intr.ie.set(~target.asMask(), true);
    try runInstructions(cpu, 100);
    try std.testing.expectEqual(0x101, cpu.reg.pc);

    // When IME is disabled and IE is enabled, interrupt is not serviced
    cpu.reg.ime = 0;
    intr.ie.set(target.asMask(), true);
    try runInstructions(cpu, 100);
    try std.testing.expectEqual(0x101, cpu.reg.pc);

    // When IME is enabled and IE is enabled, interrupt is serviced

    cpu.reg.ime = 1;
    intr.ie.set(target.asMask(), true);

    // M0 - Decrease PC
    cpu.tick();
    try std.testing.expectEqual(0x100, cpu.reg.pc);

    // M1 - Decrease SP
    cpu.tick();
    try std.testing.expectEqual(0xFFFD, cpu.reg.sp.all());

    // M2 - Load PC hi, decrease SP
    cpu.tick();
    try std.testing.expectEqual(0xFFFC, cpu.reg.sp.all());
    try std.testing.expectEqual(0x01, mmu.read(0xFFFD));

    // M3 - Load PC lo, set PC to IRQ address
    cpu.tick();
    try std.testing.expectEqual(0x00, mmu.read(0xFFFC));
    try std.testing.expectEqual(targetAddr, cpu.reg.pc);

    // M4 - Generic fetch
    cpu.tick();
    try std.testing.expectEqual(targetAddr + 1, cpu.reg.pc);
    try std.testing.expectEqual(mmu.read(targetAddr), cpu.reg.ir);

    // And we're still here after a while
    try runInstructions(cpu, 100);
    try std.testing.expectEqual(targetAddr + 1, cpu.reg.pc);
}

test "interrupt vblank" {
    try testInterrupt(.vblank, 0x40);
}

test "interrupt ppu" {
    try testInterrupt(.ppu, 0x48);
}

test "interrupt timer" {
    try testInterrupt(.timer, 0x50);
}

test "interrupt serial" {
    try testInterrupt(.serial, 0x58);
}

test "interrupt joypad" {
    try testInterrupt(.joypad, 0x60);
}

test "halt normally: ime=1 and no interrupt pending" {
    const program =
        \\ei
        \\nop
        \\halt
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
        Mmu.backing_array[0x40] = 0;
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(0, true);

    // execute ei
    cpu.tick(); // fetch ei
    cpu.tick(); // execute ei, fetch nop
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute nop
    cpu.tick(); // execute nop, fetch halt
    try std.testing.expectEqual(1, cpu.reg.ime);
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute halt
    cpu.tick(); // execute halt, fetch 0xAA

    // we are halted, cpu isn't advancing
    for (0..100) |_| {
        try std.testing.expectEqual(4, cpu.reg.pc);
        try std.testing.expect(!cpu.flags.breakpoint);
        cpu.tick();
    }

    // trigger interrupt
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // we are no longer halted, servicing interrupt
    cpu.tick(); // adjust pc
    cpu.tick(); // adjust sp
    cpu.tick(); // load pc hi
    cpu.tick(); // load pc lo
    cpu.tick(); // fetch 0x00
    try std.testing.expect(!cpu.flags.breakpoint);
    try std.testing.expectEqual(0, cpu.reg.ir);

    // we stored the correct PC
    try std.testing.expectEqual(0, Mmu.backing_array[0xFFFD]);
    try std.testing.expectEqual(3, Mmu.backing_array[0xFFFC]);
}

test "halt normally: ime=0 and no interrupt pending" {
    const program =
        \\nop
        \\halt
        \\nop
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
        Mmu.backing_array[0x40] = 0;
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(0, true);

    // execute nop
    cpu.tick(); // fetch nop
    cpu.tick(); // execute nop, fetch halt
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute halt
    cpu.tick(); // execute halt, fetch 0xAA

    // we are halted, cpu isn't advancing
    for (0..100) |_| {
        try std.testing.expectEqual(3, cpu.reg.pc);
        try std.testing.expect(!cpu.flags.breakpoint);
        cpu.tick();
    }

    // trigger interrupt
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // we are no longer halted, execute nop (since interrupts are disabled)
    cpu.tick(); // execute nop, fetch 0xAA
    try std.testing.expectEqual(4, cpu.reg.pc);
}

// halt bug is tested through specific cases

test "halt bug: ei, halt" {
    const program =
        \\ei
        \\halt
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
        Mmu.backing_array[0x40] = 0xD9; // reti
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // execute ei
    cpu.tick(); // fetch ei
    cpu.tick(); // execute ei, fetch halt
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute halt
    cpu.tick(); // execute halt, fetch 0xAA
    try std.testing.expect(!cpu.flags.breakpoint);

    // interrupt is serviced
    cpu.tick(); // adjust pc
    cpu.tick(); // adjust sp
    cpu.tick(); // load pc hi
    cpu.tick(); // load pc lo
    cpu.tick(); // fetch reti
    try std.testing.expect(!cpu.flags.breakpoint);
    try std.testing.expectEqual(0xD9, cpu.reg.ir);
    try std.testing.expect(intr.pending() == null);

    // we return from the interrupt
    cpu.tick(); // fetch pc lo
    cpu.tick(); // fetch pc hi
    cpu.tick(); // set ime, update pc
    cpu.tick(); // fetch halt
    try std.testing.expect(!cpu.flags.breakpoint);

    // we execute halt again
    cpu.tick(); // execute halt, fetch 0xAA

    // and now we're halted for good
    for (0..100) |_| {
        try std.testing.expectEqual(3, cpu.reg.pc);
        try std.testing.expect(!cpu.flags.breakpoint);
        cpu.tick();
    }
}

test "halt bug: halt, inc b " {
    const program =
        \\halt
        \\inc b
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    cpu.reg.bc.hi = 0;
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // execute halt
    cpu.tick(); // fetch halt
    cpu.tick(); // execute halt, fetch inc b
    try std.testing.expect(!cpu.flags.breakpoint);

    // first inc b
    cpu.tick(); // exit halt immediately, execute inc b and fetch it again
    try std.testing.expect(!cpu.flags.breakpoint);

    // second inc b
    cpu.tick(); // execute inc b and fetch 0xAA
    try std.testing.expect(!cpu.flags.breakpoint);
    try std.testing.expectEqual(0x02, cpu.reg.bc.hi);
}

test "halt bug: halt, ld B 4" {
    const program =
        \\halt
        \\ld B 4
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    cpu.reg.bc.setAll(0);
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // execute halt
    cpu.tick(); // fetch halt
    cpu.tick(); // execute halt, fetch 0x06
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute ld 0x06
    cpu.tick(); // exit halt immediately, read opcode 0x06 again as immediate
    cpu.tick(); // store immediate, fetch 0x04
    try std.testing.expect(!cpu.flags.breakpoint);
    try std.testing.expectEqual(0x06, cpu.reg.bc.hi);

    // execute inc b
    cpu.tick(); // execute inc b and fetch 0xAA
    try std.testing.expect(!cpu.flags.breakpoint);
    try std.testing.expectEqual(0x07, cpu.reg.bc.hi);
}

test "halt bug: halt, rst 1" {
    const program =
        \\halt
        \\rst 1
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    cpu.reg.bc.setAll(0);
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // execute halt
    cpu.tick(); // fetch halt
    cpu.tick(); // execute halt, fetch 0x06
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute rst 0x08
    cpu.tick(); // exit halt immediately, adjust sp
    cpu.tick(); // store pc hi
    cpu.tick(); // store pc lo, store target addr to pc
    cpu.tick(); // fetch 0xAA
    try std.testing.expect(!cpu.flags.breakpoint);

    // we would return back to rst
    try std.testing.expectEqual(0x00, Mmu.backing_array[0xFFFD]);
    try std.testing.expectEqual(0x01, Mmu.backing_array[0xFFFC]);
}

test "halt bug: halt, halt" {
    const program =
        \\halt
        \\halt
    ;

    {
        const assembled = try lib.tools.assembler.translate(program, std.testing.allocator, 0, null);
        defer std.testing.allocator.free(assembled);
        @memset(&Mmu.backing_array, 0xAA);
        @memcpy(Mmu.backing_array[0..assembled.len], assembled);
    }

    var container = Container.init();
    var cpu = container.get_cpu();
    cpu.setBreakpointInstruction(0xAA);
    var intr = container.get_interrupt();

    cpu.reg.pc = 0;
    cpu.reg.sp.setAll(0xFFFE);
    cpu.reg.ime = 0;
    cpu.reg.bc.setAll(0);
    intr.ie.set(InterruptKind.vblank.asMask(), true);
    intr.@"if".set(InterruptKind.vblank.asMask(), true);

    // execute halt
    cpu.tick(); // fetch halt
    cpu.tick(); // execute halt, fetch second halt
    try std.testing.expect(!cpu.flags.breakpoint);

    // execute second halt
    cpu.tick(); // exit halt immediately, execute second halt, fetch second halt again
    try std.testing.expect(!cpu.flags.breakpoint);

    // we're stuck now
    for (0..100) |_| {
        try std.testing.expectEqual(1, cpu.reg.pc);
        try std.testing.expect(!cpu.flags.breakpoint);
        try std.testing.expect(cpu.flags.double_halt);
        cpu.tick();
    }
}
