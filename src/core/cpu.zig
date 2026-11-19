const std = @import("std");

const AluRegister = @import("cpu/Alu.zig");
const FlagsRegister = AluRegister.Flags;
const InterruptKind = @import("interrupt.zig").InterruptKind;

const MemoryReferenceFn = @import("cpu/reference.zig").MemoryReference;

const logger = std.log.scoped(.cpu);

pub const WideRegister = struct {
    hi: u8,
    lo: u8,

    pub fn all(reg: *const WideRegister) u16 {
        return (@as(u16, reg.hi) << 8) | reg.lo;
    }

    pub fn setAll(reg: *WideRegister, val: u16) void {
        reg.hi = @intCast((val & 0xFF00) >> 8);
        reg.lo = @intCast(val & 0x00FF);
    }

    pub fn inc(reg: *WideRegister) void {
        reg.lo, const carry = @addWithOverflow(reg.lo, 1);
        reg.hi, _ = @addWithOverflow(reg.hi, carry);
    }

    pub fn dec(reg: *WideRegister) void {
        reg.lo, const carry = @subWithOverflow(reg.lo, 1);
        reg.hi, _ = @subWithOverflow(reg.hi, carry);
    }
};

test "register with halves" {
    var reg: WideRegister = undefined;

    reg.setAll(0xABCD);
    try std.testing.expectEqual(0xAB, reg.hi);
    try std.testing.expectEqual(0xCD, reg.lo);

    reg.hi = 0x12;
    reg.lo = 0x34;
    try std.testing.expectEqual(0x1234, reg.all());
}

// The reason for this union is that we implement BC, DE, HL as WideRegister but AF as AluRegister so this union
// allows us to use them indistinctively.
const StackRegister = union(enum) {
    AluRegister: *AluRegister,
    WideRegister: *WideRegister,

    fn all(reg: StackRegister) u16 {
        return switch (reg) {
            .AluRegister => |r| r.all(),
            .WideRegister => |r| r.all(),
        };
    }

    fn setAll(reg: StackRegister, val: u16) void {
        return switch (reg) {
            .AluRegister => |r| r.setAll(val),
            .WideRegister => |r| r.setAll(val),
        };
    }

    fn hi(reg: StackRegister) u8 {
        return switch (reg) {
            .AluRegister => |r| r.hi,
            .WideRegister => |r| r.hi,
        };
    }

    fn lo(reg: StackRegister) u8 {
        return switch (reg) {
            .AluRegister => |r| r.lo.all(),
            .WideRegister => |r| r.lo,
        };
    }
};

test "StackRegister: all and setAll for AluRegister" {
    var alu_reg = AluRegister{
        .hi = 0,
        .lo = FlagsRegister{ .z = 0, .n = 0, .h = 0, .c = 0, .rest = 0 },
    };

    StackRegister.setAll(StackRegister{ .AluRegister = &alu_reg }, 0xABCD);
    const result = StackRegister.all(StackRegister{ .AluRegister = &alu_reg });
    try std.testing.expectEqual(@as(u16, 0xABCD), result);
}

test "StackRegister: all and setAll for WideRegister" {
    var reg_wh = WideRegister{
        .hi = 0,
        .lo = 0,
    };

    StackRegister.setAll(StackRegister{ .WideRegister = &reg_wh }, 0x1234);
    const result = StackRegister.all(StackRegister{ .WideRegister = &reg_wh });
    try std.testing.expectEqual(@as(u16, 0x1234), result);
}

test "StackRegister: hi and lo for AluRegister" {
    var alu_reg = AluRegister{
        .hi = 0xA1,
        .lo = FlagsRegister{ .z = 0, .n = 0, .h = 0, .c = 0, .rest = 0xB2 >> 4 },
    };
    // Assume .Lo.all() gives full byte from bitfields — if not, adjust accordingly.
    StackRegister.setAll(StackRegister{ .AluRegister = &alu_reg }, 0xA1B2);
    const stack_reg = StackRegister{ .AluRegister = &alu_reg };
    try std.testing.expectEqual(@as(u8, 0xA1), StackRegister.hi(stack_reg));
    try std.testing.expectEqual(@as(u8, 0xB2), StackRegister.lo(stack_reg));
}

test "StackRegister: hi and lo for WideRegister" {
    var reg_wh = WideRegister{
        .hi = 0xC3,
        .lo = 0xD4,
    };
    const stack_reg = StackRegister{ .WideRegister = &reg_wh };
    try std.testing.expectEqual(@as(u8, 0xC3), StackRegister.hi(stack_reg));
    try std.testing.expectEqual(@as(u8, 0xD4), StackRegister.lo(stack_reg));
}

const RegisterBank = struct {
    af: AluRegister,
    bc: WideRegister,
    de: WideRegister,

    hl: WideRegister,

    sp: WideRegister,
    pc: u16,

    ir: u8,
    wz: WideRegister,

    ime: u1,
};

pub const CpuFlag = struct {
    illegal: bool = false,
    breakpoint: bool = false,
    double_halt: bool = false,
};

fn MicroOpTracker(State: type) type {
    return struct {
        const This = @This();
        const Tag = std.meta.Tag(State);

        unchecked_state: State = .none,

        fn init() This {
            return .{
                .unchecked_state = .{
                    .none = {},
                },
            };
        }

        fn set(self: *This, value: State) void {
            self.unchecked_state = value;
        }

        fn reset(self: *This) void {
            self.unchecked_state = .{ .none = {} };
        }

        fn resolve(self: This, comptime which: Tag) @FieldType(State, @tagName(which)) {
            if (std.meta.activeTag(self.unchecked_state) != which) {
                @panic("Incorrect CPU micro-op state");
            }
            return @field(self.unchecked_state, @tagName(which));
        }
    };
}

pub fn Cpu(Mmu: type, Interrupt: type, warn: bool) type {
    const interrupt_vectors = [_]u16{ 0x40, 0x48, 0x50, 0x58, 0x60 };

    const MemoryReference = MemoryReferenceFn(Mmu);

    const CpuOp1Union = union(enum) {
        none: void,
        aux_intermediate: u8,
        next_alu_op: *const fn (*AluRegister, u8) u8,
        next_alu_op_bit: *const fn (u8, u3) u8,
        next_alu_op_bit_test: *const fn (*AluRegister, u8, u3) void,
        to_8bit: MemoryReference,
        ptr_reg_stack: StackRegister,
        ptr_reg_16bit: *WideRegister,
        pending_interrupt: InterruptKind,
    };

    const CpuOp2Union = union(enum) {
        none: void,
        bit_idx: u3,
        from_8bit: MemoryReference,
        jump_sets_ime: bool,
    };

    const CpuOp3Union = union(enum) {
        none: void,
        extended_alu_op_target: MemoryReference,
    };

    return struct {
        const This = @This();

        const SelfRefCpuMethod = struct {
            func: *const fn (*This) SelfRefCpuMethod,

            fn init(func: *const fn (*This) SelfRefCpuMethod) SelfRefCpuMethod {
                return SelfRefCpuMethod{
                    .func = func,
                };
            }
        };

        mmu: *Mmu,
        intr: *Interrupt,
        reg: RegisterBank,

        next_tick: SelfRefCpuMethod,
        next_op_1: MicroOpTracker(CpuOp1Union),
        next_op_2: MicroOpTracker(CpuOp2Union),
        next_op_3: MicroOpTracker(CpuOp3Union),

        should_enable_interrupt_after_next_instruction: bool,
        should_enable_interrupt_after_current_instruction: bool,

        breakpoint_instruction: ?u8,

        flags: CpuFlag,
        halted: bool,

        pub inline fn init(mmu: *Mmu, intr: *Interrupt) This {
            return This{
                .mmu = mmu,
                .intr = intr,
                .reg = .{
                    .af = .{
                        .hi = 0xAA,
                        .lo = .{
                            .c = 1,
                            .h = 1,
                            .n = 1,
                            .z = 1,
                            .rest = 0xA,
                        },
                    },
                    .bc = .{
                        .hi = 0xAA,
                        .lo = 0xAA,
                    },
                    .de = .{
                        .hi = 0xAA,
                        .lo = 0xAA,
                    },
                    .hl = .{
                        .hi = 0xAA,
                        .lo = 0xAA,
                    },
                    .sp = .{
                        .hi = 0xAA,
                        .lo = 0xAA,
                    },
                    .pc = 0xAAAA,
                    .ir = 0x00, // nop
                    .wz = .{
                        .hi = 0xAA,
                        .lo = 0xAA,
                    },
                    .ime = 1,
                },
                .next_tick = SelfRefCpuMethod.init(This.decodeOpcode),
                .next_op_1 = .init(),
                .next_op_2 = .init(),
                .next_op_3 = .init(),
                .should_enable_interrupt_after_next_instruction = false,
                .should_enable_interrupt_after_current_instruction = false,
                .breakpoint_instruction = null,
                .flags = .{},
                .halted = false,
            };
        }

        pub inline fn setBreakpointInstruction(self: *This, instr: ?u8) void {
            self.breakpoint_instruction = instr;
        }

        pub inline fn getFlags(self: *const This) CpuFlag {
            return self.flags;
        }

        pub inline fn setFlags(self: *This, flags: CpuFlag) void {
            self.flags = flags;
        }

        pub inline fn resetFlags(self: *This) void {
            self.flags = .{};
        }

        pub inline fn isInstructionBoundary(self: *const This) bool {
            return self.next_tick.func == This.decodeOpcode;
        }

        pub fn tick(self: *This) void {
            if (self.isInstructionBoundary()) {
                self.onInstructionStart();
            }

            if (self.halted) {
                return;
            }

            self.next_tick = self.next_tick.func(self);

            if (self.isInstructionBoundary()) {
                self.onInstructionEnd();
            }
        }

        fn onInstructionStart(self: *This) void {
            self.next_op_1.reset();
            self.next_op_2.reset();
            self.next_op_3.reset();

            if (self.should_enable_interrupt_after_next_instruction) {
                self.should_enable_interrupt_after_next_instruction = false;
                self.should_enable_interrupt_after_current_instruction = true;
            }

            if (self.intr.pending() != null) {
                if (self.reg.ime == 1) {
                    // overwrite next tick to start servicing the interrupt instead
                    self.next_tick = SelfRefCpuMethod.init(This.executeInterrupt);
                }
                self.halted = false;
            }
        }

        fn onInstructionEnd(self: *This) void {
            if (self.should_enable_interrupt_after_current_instruction) {
                self.reg.ime = 1;
                self.should_enable_interrupt_after_current_instruction = false;
            }
        }

        // DECODE //

        fn decodeOpcode(self: *This) SelfRefCpuMethod {
            self.flags.illegal = false;
            if (self.breakpoint_instruction != null and self.reg.ir == self.breakpoint_instruction) {
                self.flags.breakpoint = true;
            }

            // Decoding logic from pan docs.
            const block: u2 = @intCast((self.reg.ir & 0b11_000000) >> 6);
            return switch (block) {
                0b00 => self.decodeBlock0(),
                0b01 => self.decodeBlock1(),
                0b10 => self.decodeBlock2(),
                0b11 => self.decodeBlock3(),
            };
        }

        fn decodeBlock0(self: *This) SelfRefCpuMethod {
            const suffix: u3 = @intCast(self.reg.ir & 0b00_000_111);

            switch (suffix) {
                0b000 => {
                    const bit5: u1 = @intCast((self.reg.ir & 0b00_100_000) >> 5);
                    const bit43: u2 = @intCast((self.reg.ir & 0b00_011_000) >> 3);

                    if (bit5 == 1) {
                        return self.executeJumpRelativeConditional();
                    }

                    switch (bit43) {
                        0b00 => {
                            return self.executeNop();
                        },
                        0b01 => {
                            return self.fetchImmediateAndContinue(This.executeLoadStackPointerToImmediateIndirect);
                        },
                        0b10 => {
                            return self.executeStop();
                        },
                        0b11 => {
                            return self.fetchImmediateAndContinue(This.executeJumpToRelative);
                        },
                    }
                },
                0b001 => {
                    const bit3: u1 = @intCast((self.reg.ir & 0b00_001_000) >> 3);

                    if (bit3 == 1) {
                        return self.executeAddRegister16BitToRegisterHL();
                    } else {
                        return self.fetchImmediateAndContinue(This.executeLoad16BitRegisterFetchHighByte);
                    }
                },
                0b010 => {
                    return self.executeLoadIndirectRegister16BitAccumulator();
                },
                0b011 => {
                    return self.executeIncDecRegister16Bit();
                },
                0b100 => {
                    return self.executeIncDecRegister8Bit();
                },
                0b101 => {
                    return self.executeIncDecRegister8Bit();
                },
                0b110 => {
                    return self.fetchImmediateAndContinue(This.executeLoadImmediateToRegister8Bit);
                },
                0b111 => {
                    const bit543: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
                    switch (bit543) {
                        0b000 => return self.executeRotateLeftThroughCarryAccumulator(),
                        0b001 => return self.executeRotateRightThroughCarryAccumulator(),
                        0b010 => return self.executeRotateLeftAccumulator(),
                        0b011 => return self.executeRotateRightAccumulator(),
                        0b100 => return self.executeDecimalAdjustAccumulator(),
                        0b101 => return self.executeComplementAccumulator(),
                        0b110 => return self.executeSetCarryFlag(),
                        0b111 => return self.executeComplementCarryFlag(),
                    }
                },
            }
        }

        fn decodeBlock1(self: *This) SelfRefCpuMethod {
            if (self.reg.ir == 0b01_110_110) {
                return self.executeHalt();
            }
            return self.executeRegisterToRegisterLoad8Bit();
        }

        fn decodeBlock2(self: *This) SelfRefCpuMethod {
            const infix: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
            return switch (infix) {
                0b000 => self.runAluOperationOnRegister8Bit(This.doAdd),
                0b001 => self.runAluOperationOnRegister8Bit(This.doAdd), // with carry
                0b010 => self.runAluOperationOnRegister8Bit(This.doSub),
                0b011 => self.runAluOperationOnRegister8Bit(This.doSub), // with carry
                0b100 => self.runAluOperationOnRegister8Bit(This.doAnd),
                0b101 => self.runAluOperationOnRegister8Bit(This.doXor),
                0b110 => self.runAluOperationOnRegister8Bit(This.doOr),
                0b111 => self.runAluOperationOnRegister8Bit(This.doCmp),
            };
        }

        fn decodeBlock3(self: *This) SelfRefCpuMethod {
            const suffix: u3 = @intCast(self.reg.ir & 0b00_000_111);
            switch (suffix) {
                0b000 => {
                    const bit5: u1 = @intCast((self.reg.ir & 0b00_100_000) >> 5);
                    if (bit5 == 0) {
                        return self.executeReturnConditional();
                    }

                    const bit43: u2 = @intCast((self.reg.ir & 0b00_011_000) >> 3);
                    return switch (bit43) {
                        0b00 => self.fetchImmediateAndContinue(This.executeLoadFromAccumulatorImmediateIndirectToHighRam),
                        0b01 => self.fetchImmediateAndContinue(This.executeAddToStackPointerRelative),
                        0b10 => self.fetchImmediateAndContinue(This.executeLoadAccumulatorImmediateIndirectFromHighRam),
                        0b11 => self.fetchImmediateAndContinue(This.executeLoadHLFromAdjustedStackPointer),
                    };
                },
                0b001 => {
                    const bit3: u1 = @intCast((self.reg.ir & 0b00_001_000) >> 3);
                    if (bit3 == 0) {
                        return self.executePop();
                    }

                    const bit54: u2 = @intCast((self.reg.ir & 0b00_110_000) >> 4);
                    return switch (bit54) {
                        0b00 => self.executeReturn(),
                        0b01 => self.executeReturnFromInterrupt(),
                        0b10 => self.executeJumpToHL(),
                        0b11 => self.executeLoadSPRegisterFromHLRegister(),
                    };
                },
                0b010 => {
                    const bit5: u1 = @intCast((self.reg.ir & 0b00_100_000) >> 5);
                    if (bit5 == 0) {
                        return self.fetchImmediateAndContinue(This.executeJumpToImmediateConditional);
                    }

                    const bit43: u2 = @intCast((self.reg.ir & 0b00_011_000) >> 3);
                    return switch (bit43) {
                        0b00 => self.executeLoadIndirectRegisterCStackAccumulator(),
                        0b10 => self.executeLoadIndirectRegisterCStackAccumulator(),
                        0b01 => self.fetchImmediateAndContinue(This.executeLoadImmediateIndirectFromAccumulator),
                        0b11 => self.fetchImmediateAndContinue(This.executeLoadAccumulatorImmediateIndirect),
                    };
                },
                0b011 => {
                    const infix: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
                    return switch (infix) {
                        0b000 => self.fetchImmediateAndContinue(This.executeJumpToImmediate),
                        0b001 => self.executePrefix(),
                        0b110 => self.executeDisableInterrupt(),
                        0b111 => self.executeEnableInterrupt(),
                        else => self.executeIllegalInstruction(),
                    };
                },
                0b100 => {
                    const bit5: u1 = @intCast((self.reg.ir & 0b00_100_000) >> 5);
                    if (bit5 == 1) {
                        return self.executeIllegalInstruction();
                    }
                    return self.fetchImmediateAndContinue(This.executeCallConditional);
                },
                0b101 => {
                    const bit3: u1 = @intCast((self.reg.ir & 0b00_001_000) >> 3);
                    if (bit3 == 0) {
                        return self.executePush();
                    }

                    if ((self.reg.ir & 0b00_110_000) != 0) {
                        return self.executeIllegalInstruction();
                    }

                    return self.fetchImmediateAndContinue(This.executeCall);
                },
                0b110 => {
                    const infix: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
                    return switch (infix) {
                        0b000 => self.fetchImmediateAndContinue(This.doAdd),
                        0b001 => self.fetchImmediateAndContinue(This.doAdd), // with carry
                        0b010 => self.fetchImmediateAndContinue(This.doSub),
                        0b011 => self.fetchImmediateAndContinue(This.doSub), // with carry
                        0b100 => self.fetchImmediateAndContinue(This.doAnd),
                        0b101 => self.fetchImmediateAndContinue(This.doXor),
                        0b110 => self.fetchImmediateAndContinue(This.doOr),
                        0b111 => self.fetchImmediateAndContinue(This.doCmp),
                    };
                },
                0b111 => {
                    return self.executeCallRestart();
                },
            }
        }

        fn decodePushPopRegister(self: *This) void {
            const reg: u2 = @intCast((self.reg.ir & 0b00_11_0000) >> 4);
            const reg_ptr = self.ptrRegStack(reg);
            self.next_op_1.set(.{ .ptr_reg_stack = reg_ptr });
        }

        fn decodeHighRamReferenceFromImmediate(self: *This) MemoryReference {
            const addr = 0xFF00 | @as(u16, self.reg.wz.lo);
            return MemoryReference.fromMemory(self.mmu, addr);
        }

        // EXECUTE //

        fn executePrefix(self: *This) SelfRefCpuMethod {
            self.reg.ir = self.fetchPC();
            return SelfRefCpuMethod.init(This.executeOpcodePrefixed);
        }

        fn executeIllegalInstruction(self: *This) SelfRefCpuMethod {
            self.flags.illegal = true;
            if (warn) {
                logger.warn("Attempt to decode illegal instruction 0x{X:0>2} on address 0x{X:0>4}", .{ self.reg.ir, self.reg.pc });
            }
            // close enough for now, this should stall the cpu in a state where it never services interrupts, etc
            return SelfRefCpuMethod.init(This.decodeOpcode);
        }

        fn executeNop(self: *This) SelfRefCpuMethod {
            return self.fetchOpcode();
        }

        fn executeHalt(self: *This) SelfRefCpuMethod {
            self.halted = true;

            // Variation of fetchOpcode where we might fail to increment the PC due to the HALT bug
            self.reg.ir = self.mmu.read(self.reg.pc);
            if (self.reg.ime == 1 or self.intr.pending() == null) {
                // https://gbdev.io/pandocs/halt.html#halt
                self.reg.pc +%= 1;
            } else {
                if (warn) {
                    logger.warn("halt bug: failing to increment PC", .{});
                }
                if (self.reg.ir == 0b01_110_110) { // halt again
                    if (warn) {
                        logger.warn("double halt bug detected: CPU is stalled", .{});
                    }
                    self.flags.double_halt = true;
                }
            }

            return SelfRefCpuMethod.init(This.decodeOpcode);
        }

        fn executeStop(self: *This) SelfRefCpuMethod {
            // TODO
            return self.fetchOpcode();
        }

        fn executeDisableInterrupt(self: *This) SelfRefCpuMethod {
            self.should_enable_interrupt_after_next_instruction = false;
            self.should_enable_interrupt_after_current_instruction = false;
            self.reg.ime = 0;
            return self.fetchOpcode();
        }

        fn executeEnableInterrupt(self: *This) SelfRefCpuMethod {
            self.should_enable_interrupt_after_next_instruction = true;
            return self.fetchOpcode();
        }

        fn executeRegisterToRegisterLoad8Bit(self: *This) SelfRefCpuMethod {
            const to: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
            const from: u3 = @intCast(self.reg.ir & 0b00_000_111);

            const from_ptr = self.ptrReg8Bit(from);
            const to_ptr = self.ptrReg8Bit(to);

            self.next_op_1.set(.{ .to_8bit = to_ptr });
            self.next_op_2.set(.{ .from_8bit = from_ptr });

            if (from == 0b110) { // from indirect HL
                self.reg.wz.lo = from_ptr.read();
                self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
                return SelfRefCpuMethod.init(This.load8BitAndFetch);
            }

            return self.load8BitAndFetch();
        }

        fn executeLoadImmediateToRegister8Bit(self: *This) SelfRefCpuMethod {
            const to: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
            self.next_op_1.set(.{ .to_8bit = self.ptrReg8Bit(to) });
            self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
            return self.load8BitAndFetch();
        }

        fn executeLoadImmediateIndirectFromAccumulator(self: *This) SelfRefCpuMethod {
            return self.fetchImmediateHighAndContinue(This.loadAddrOnTempRegisterFromAccumulator);
        }

        fn executeLoadAccumulatorImmediateIndirect(self: *This) SelfRefCpuMethod {
            return self.fetchImmediateHighAndContinue(This.loadMemoryToTempRegisterThenAccumulator);
        }

        fn executeLoadIndirectRegister16BitAccumulator(self: *This) SelfRefCpuMethod {
            const to_accumulator = (self.reg.ir & 0b00_001_000) != 0;
            const is_indirect_hl = (self.reg.ir & 0b00_100_000) != 0;

            const addr = if (is_indirect_hl) blk: {
                const addr = self.reg.hl.all();
                const is_decrement = (self.reg.ir & 0b00_010_000) != 0;
                if (is_decrement) {
                    self.dec16Bit(&self.reg.hl);
                } else {
                    self.inc16Bit(&self.reg.hl);
                }
                break :blk addr;
            } else blk: {
                const reg: u2 = @intCast((self.reg.ir & 0b00_010_000) >> 4);
                const reg_ptr = self.ptrReg16Bit(reg);
                break :blk reg_ptr.all();
            };

            const accumulator_reference = MemoryReference.fromPointer(&self.reg.af.hi);

            if (to_accumulator) {
                self.reg.wz.lo = self.mmu.read(addr);
                self.next_op_1.set(.{ .to_8bit = accumulator_reference });
                self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
                return SelfRefCpuMethod.init(This.load8BitAndFetch);
            } else {
                self.next_op_1.set(.{ .to_8bit = MemoryReference.fromMemory(self.mmu, addr) });
                self.next_op_2.set(.{ .from_8bit = accumulator_reference });
                return self.load8BitAndFetch();
            }
        }

        fn executeLoadIndirectRegisterCStackAccumulator(self: *This) SelfRefCpuMethod {
            const to_accumulator = (self.reg.ir & 0b00_010_000) != 0;
            const addr = 0xFF00 | @as(u16, self.reg.bc.lo);

            const accumulator_reference = MemoryReference.fromPointer(&self.reg.af.hi);

            if (to_accumulator) {
                self.reg.wz.lo = self.mmu.read(addr);
                self.next_op_1.set(.{ .to_8bit = accumulator_reference });
                self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
                return SelfRefCpuMethod.init(This.load8BitAndFetch);
            } else {
                self.next_op_1.set(.{ .to_8bit = MemoryReference.fromMemory(self.mmu, addr) });
                self.next_op_2.set(.{ .from_8bit = accumulator_reference });
                return self.load8BitAndFetch();
            }
        }

        fn executeLoadAccumulatorImmediateIndirectFromHighRam(self: *This) SelfRefCpuMethod {
            self.reg.wz.lo = self.decodeHighRamReferenceFromImmediate().read();
            return SelfRefCpuMethod.init(This.loadTempRegisterToAccumulator);
        }

        fn executeLoadFromAccumulatorImmediateIndirectToHighRam(self: *This) SelfRefCpuMethod {
            self.decodeHighRamReferenceFromImmediate().write(self.reg.af.hi);
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn executeLoad16BitRegisterFetchHighByte(self: *This) SelfRefCpuMethod {
            const reg: u2 = @intCast((self.reg.ir & 0b00_11_0000) >> 4);
            const reg_ptr = self.ptrReg16Bit(reg);
            self.next_op_1.set(.{ .ptr_reg_16bit = reg_ptr });
            return self.fetchImmediateHighAndContinue(This.loadTempRegisterTo16BitRegister);
        }

        fn executeLoadStackPointerToImmediateIndirect(self: *This) SelfRefCpuMethod {
            return self.fetchImmediateHighAndContinue(This.loadStackPointerToTempRegisterIndirect);
        }

        fn executeLoadSPRegisterFromHLRegister(self: *This) SelfRefCpuMethod {
            self.reg.sp.setAll(self.reg.hl.all());
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn executePush(self: *This) SelfRefCpuMethod {
            self.decodePushPopRegister();
            return self.decrementSPAndContinue(This.pushHighByte);
        }

        fn executePop(self: *This) SelfRefCpuMethod {
            self.decodePushPopRegister();
            self.reg.wz.lo = self.mmu.read(self.reg.sp.all());
            return self.incrementSPAndContinue(This.popHighByte);
        }

        fn executeLoadHLFromAdjustedStackPointer(self: *This) SelfRefCpuMethod {
            self.reg.hl.lo = self.reg.af.addReturn(self.reg.sp.lo, self.reg.wz.lo, 0, 0);
            return SelfRefCpuMethod.init(This.loadHLFromAdjustedStackPointerHighByte);
        }

        fn executeIncDecRegister8Bit(self: *This) SelfRefCpuMethod {
            const reg: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
            const reg_ptr = self.ptrReg8Bit(reg);
            self.next_op_1.set(.{ .to_8bit = reg_ptr });

            if (reg == 0b110) { // indirect HL
                self.reg.wz.lo = reg_ptr.read();
                self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
                return SelfRefCpuMethod.init(This.doIncDecRegister);
            }

            self.next_op_2.set(.{ .from_8bit = reg_ptr });
            return self.doIncDecRegister();
        }

        fn executeComplementCarryFlag(self: *This) SelfRefCpuMethod {
            self.reg.af.ccf();
            return self.fetchOpcode();
        }

        fn executeSetCarryFlag(self: *This) SelfRefCpuMethod {
            self.reg.af.scf();
            return self.fetchOpcode();
        }

        fn executeDecimalAdjustAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.af.daa();
            return self.fetchOpcode();
        }

        fn executeComplementAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.af.cpl();
            return self.fetchOpcode();
        }

        fn executeIncDecRegister16Bit(self: *This) SelfRefCpuMethod {
            const is_decrement = (self.reg.ir & 0b00_001_000) != 0;
            const reg_code: u2 = @intCast((self.reg.ir & 0b00_110_000) >> 4);
            const reg_ptr = self.ptrReg16Bit(reg_code);
            if (is_decrement) {
                self.dec16Bit(reg_ptr);
            } else {
                self.inc16Bit(reg_ptr);
            }
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn executeAddRegister16BitToRegisterHL(self: *This) SelfRefCpuMethod {
            const reg_code: u2 = @intCast((self.reg.ir & 0b00_11_0000) >> 4);
            const reg_ptr = self.ptrReg16Bit(reg_code);
            self.next_op_1.set(.{ .ptr_reg_16bit = reg_ptr });

            self.reg.hl.lo = self.reg.af.addReturn(self.reg.hl.lo, reg_ptr.lo, 0, self.reg.af.lo.z);
            return SelfRefCpuMethod.init(This.executeAddRegister16BitToRegisterHLHighByte);
        }

        fn executeAddRegister16BitToRegisterHLHighByte(self: *This) SelfRefCpuMethod {
            const reg_ptr = self.next_op_1.resolve(.ptr_reg_16bit);
            self.reg.hl.hi = self.reg.af.addReturn(self.reg.hl.hi, reg_ptr.hi, 1, self.reg.af.lo.z);
            return self.fetchOpcode();
        }

        fn executeRotateLeftThroughCarryAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.af.hi = self.reg.af.rlc(self.reg.af.hi);
            self.reg.af.lo.z = 0;
            return self.fetchOpcode();
        }

        fn executeRotateRightThroughCarryAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.af.hi = self.reg.af.rrc(self.reg.af.hi);
            self.reg.af.lo.z = 0;
            return self.fetchOpcode();
        }

        fn executeRotateLeftAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.af.hi = self.reg.af.rl(self.reg.af.hi);
            self.reg.af.lo.z = 0;
            return self.fetchOpcode();
        }

        fn executeRotateRightAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.af.hi = self.reg.af.rr(self.reg.af.hi);
            self.reg.af.lo.z = 0;
            return self.fetchOpcode();
        }

        fn executeAddToStackPointerRelative(self: *This) SelfRefCpuMethod {
            self.next_op_1.set(.{ .aux_intermediate = self.reg.wz.lo });
            self.reg.wz.lo = self.reg.af.addReturn(self.reg.sp.lo, self.next_op_1.resolve(.aux_intermediate), 0, 0);
            return SelfRefCpuMethod.init(This.addToStackPointerRelativeHighByte);
        }

        fn executeJumpToHL(self: *This) SelfRefCpuMethod {
            self.next_op_1.set(.{ .ptr_reg_16bit = &self.reg.hl });
            return self.jumpToRegister();
        }

        fn executeJumpToRelative(self: *This) SelfRefCpuMethod {
            const res = AluRegister.addInterpretSignedNoFlags(self.reg.pc, self.reg.wz.lo);
            self.reg.wz.setAll(res);
            return SelfRefCpuMethod.init(This.loadTempRegisterToProgramCounterAndFetch);
        }

        fn executeJumpToImmediate(self: *This) SelfRefCpuMethod {
            return self.fetchImmediateHighAndContinue(This.loadTempRegisterToProgramCounterAndFetchLater);
        }

        fn executeJumpRelativeConditional(self: *This) SelfRefCpuMethod {
            const cond: u2 = @intCast((self.reg.ir & 0b00_11_000) >> 3);
            if (self.reg.af.cond(cond)) {
                return self.fetchImmediateAndContinue(This.jumpRelativeConditionalDoRelative);
            } else {
                return self.fetchImmediateAndContinue(This.fetchOpcode);
            }
        }

        fn executeJumpToImmediateConditional(self: *This) SelfRefCpuMethod {
            self.reg.wz.hi = self.fetchPC();
            const cond: u2 = @intCast((self.reg.ir & 0b000_11_000) >> 3);
            if (self.reg.af.cond(cond)) {
                return SelfRefCpuMethod.init(This.loadTempRegisterToProgramCounterAndFetchLater);
            } else {
                return SelfRefCpuMethod.init(This.fetchOpcode);
            }
        }

        fn executeCall(self: *This) SelfRefCpuMethod {
            return self.fetchImmediateHighAndContinue(This.pushProgramCounterAndJump);
        }

        fn executeCallConditional(self: *This) SelfRefCpuMethod {
            self.reg.wz.hi = self.fetchPC();
            const cond: u2 = @intCast((self.reg.ir & 0b000_11_000) >> 3);
            if (self.reg.af.cond(cond)) {
                return SelfRefCpuMethod.init(This.pushProgramCounterAndJump);
            } else {
                return SelfRefCpuMethod.init(This.fetchOpcode);
            }
        }

        fn executeReturn(self: *This) SelfRefCpuMethod {
            self.next_op_2.set(.{ .jump_sets_ime = false });
            return self.returnFirstByte();
        }

        fn executeReturnConditional(self: *This) SelfRefCpuMethod {
            const cond: u2 = @intCast((self.reg.ir & 0b000_11_000) >> 3);
            if (self.reg.af.cond(cond)) {
                self.next_op_2.set(.{ .jump_sets_ime = false });
                return SelfRefCpuMethod.init(This.returnFirstByte);
            } else {
                return SelfRefCpuMethod.init(This.fetchOpcode);
            }
        }

        fn executeReturnFromInterrupt(self: *This) SelfRefCpuMethod {
            self.next_op_2.set(.{ .jump_sets_ime = true });
            return self.returnFirstByte();
        }

        fn executeCallRestart(self: *This) SelfRefCpuMethod {
            return self.decrementSPAndContinue(This.restartStoreFirstByte);
        }

        fn executeOpcodePrefixed(self: *This) SelfRefCpuMethod {
            const op1: u2 = @intCast((self.reg.ir & 0b11_000_000) >> 6);
            const op2: u3 = @intCast((self.reg.ir & 0b00_111_000) >> 3);
            const regIdx: u3 = @intCast(self.reg.ir & 0b00_000_111);
            const ref = self.ptrReg8Bit(regIdx);
            self.next_op_3.set(.{ .extended_alu_op_target = ref });

            if (ref == .mem_ref) {
                self.reg.wz.lo = ref.read();
            }

            switch (op1) {
                0b00 => { // shift/rotate/swap
                    self.next_op_1.set(.{ .next_alu_op = switch (op2) {
                        0b000 => AluRegister.rlc,
                        0b001 => AluRegister.rrc,
                        0b010 => AluRegister.rl,
                        0b011 => AluRegister.rr,
                        0b100 => AluRegister.sla,
                        0b101 => AluRegister.sra,
                        0b110 => AluRegister.swap,
                        0b111 => AluRegister.srl,
                    } });
                    if (ref == .mem_ref) {
                        return SelfRefCpuMethod.init(This.extendedAluOpOnMemory);
                    }
                    ref.write(self.next_op_1.resolve(.next_alu_op)(&self.reg.af, ref.read()));
                    return self.fetchOpcode();
                },
                0b01 => { // bit test
                    self.next_op_1.set(.{ .next_alu_op_bit_test = AluRegister.bit });
                    if (ref == .mem_ref) {
                        self.next_op_2.set(.{ .bit_idx = op2 });
                        return SelfRefCpuMethod.init(This.extendedAluOpOnMemoryBitsTest);
                    }
                    self.next_op_1.resolve(.next_alu_op_bit_test)(&self.reg.af, ref.read(), op2);
                    return self.fetchOpcode();
                },
                else => { // bit set/reset
                    self.next_op_1.set(.{ .next_alu_op_bit = switch (op1) {
                        0b10 => AluRegister.res,
                        0b11 => AluRegister.set,
                        else => unreachable,
                    } });
                    if (ref == .mem_ref) {
                        self.next_op_2.set(.{ .bit_idx = op2 });
                        return SelfRefCpuMethod.init(This.extendedAluOpOnMemoryBits);
                    }
                    ref.write(self.next_op_1.resolve(.next_alu_op_bit)(ref.read(), op2));
                    return self.fetchOpcode();
                },
            }
        }

        fn executeInterrupt(self: *This) SelfRefCpuMethod {
            // https://gist.github.com/SonoSooS/c0055300670d678b5ae8433e20bea595#isr-and-nmi
            return self.decrementPCAndContinue(This.decrementSPForIRQ);
        }

        // HELPERS //

        fn inc16Bit(_: *This, reg: *WideRegister) void {
            // this will be useful for the oam corruption bug
            reg.inc();
        }

        fn dec16Bit(_: *This, reg: *WideRegister) void {
            // this will be useful for the oam corruption bug
            reg.dec();
        }

        fn fetchImmediateAndContinue(self: *This, handler: fn (*This) SelfRefCpuMethod) SelfRefCpuMethod {
            self.reg.wz.lo = self.fetchPC();
            return SelfRefCpuMethod.init(handler);
        }

        fn fetchImmediateHighAndContinue(self: *This, handler: fn (*This) SelfRefCpuMethod) SelfRefCpuMethod {
            self.reg.wz.hi = self.fetchPC();
            return SelfRefCpuMethod.init(handler);
        }

        fn incrementSPAndContinue(self: *This, handler: fn (*This) SelfRefCpuMethod) SelfRefCpuMethod {
            self.inc16Bit(&self.reg.sp);
            return SelfRefCpuMethod.init(handler);
        }

        fn decrementSPAndContinue(self: *This, handler: fn (*This) SelfRefCpuMethod) SelfRefCpuMethod {
            self.dec16Bit(&self.reg.sp);
            return SelfRefCpuMethod.init(handler);
        }

        fn decrementPCAndContinue(self: *This, handler: fn (*This) SelfRefCpuMethod) SelfRefCpuMethod {
            self.reg.pc -%= 1;
            return SelfRefCpuMethod.init(handler);
        }

        fn fetchPC(self: *This) u8 {
            const val = self.mmu.read(self.reg.pc);
            self.reg.pc +%= 1;
            return val;
        }

        fn fetchOpcode(self: *This) SelfRefCpuMethod {
            self.reg.ir = self.fetchPC();
            return SelfRefCpuMethod.init(This.decodeOpcode);
        }

        fn load8BitAndFetch(self: *This) SelfRefCpuMethod {
            self.next_op_1.resolve(.to_8bit).write(self.next_op_2.resolve(.from_8bit).read());

            if (self.next_op_1.resolve(.to_8bit) == .mem_ref or self.next_op_2.resolve(.from_8bit) == .mem_ref) {
                return SelfRefCpuMethod.init(This.fetchOpcode);
            } else {
                return self.fetchOpcode();
            }
        }

        fn loadMemoryToTempRegisterThenAccumulator(self: *This) SelfRefCpuMethod {
            self.reg.wz.lo = self.mmu.read(self.reg.wz.all());
            self.next_op_1.set(.{ .to_8bit = MemoryReference.fromPointer(&self.reg.af.hi) });
            self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
            return SelfRefCpuMethod.init(This.load8BitAndFetch);
        }

        fn loadAddrOnTempRegisterFromAccumulator(self: *This) SelfRefCpuMethod {
            self.next_op_1.set(.{ .to_8bit = MemoryReference.fromMemory(self.mmu, self.reg.wz.all()) });
            self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.af.hi) });
            return self.load8BitAndFetch();
        }

        fn loadTempRegisterToAccumulator(self: *This) SelfRefCpuMethod {
            self.next_op_1.set(.{ .to_8bit = MemoryReference.fromPointer(&self.reg.af.hi) });
            self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.wz.lo) });
            return self.load8BitAndFetch();
        }

        fn loadTempRegisterTo16BitRegister(self: *This) SelfRefCpuMethod {
            self.next_op_1.resolve(.ptr_reg_16bit).setAll(self.reg.wz.all());
            return self.fetchOpcode();
        }

        fn loadTempRegisterToProgramCounterAndFetch(self: *This) SelfRefCpuMethod {
            self.reg.pc = self.reg.wz.all();
            return self.fetchOpcode();
        }

        fn loadTempRegisterToProgramCounterAndFetchLater(self: *This) SelfRefCpuMethod {
            self.reg.pc = self.reg.wz.all();
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn loadStackPointerToTempRegisterIndirect(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.wz.all(), self.reg.sp.lo);
            self.inc16Bit(&self.reg.wz);
            self.next_op_1.set(.{ .to_8bit = MemoryReference.fromMemory(self.mmu, self.reg.wz.all()) });
            self.next_op_2.set(.{ .from_8bit = MemoryReference.fromPointer(&self.reg.sp.hi) });
            return SelfRefCpuMethod.init(This.load8BitAndFetch);
        }

        fn pushHighByte(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), self.next_op_1.resolve(.ptr_reg_stack).hi());
            return self.decrementSPAndContinue(This.pushLowByte);
        }

        fn pushLowByte(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), self.next_op_1.resolve(.ptr_reg_stack).lo());
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn popHighByte(self: *This) SelfRefCpuMethod {
            self.reg.wz.hi = self.mmu.read(self.reg.sp.all());
            return self.incrementSPAndContinue(This.popCopyToRegister);
        }

        fn popCopyToRegister(self: *This) SelfRefCpuMethod {
            self.next_op_1.resolve(.ptr_reg_stack).setAll(self.reg.wz.all());
            return self.fetchOpcode();
        }

        fn loadHLFromAdjustedStackPointerHighByte(self: *This) SelfRefCpuMethod {
            self.reg.hl.hi = self.reg.af.addAdj(self.reg.sp.hi, self.reg.wz.lo);
            return self.fetchOpcode();
        }

        fn runAluOperationOnRegister8Bit(self: *This, next: fn (self: *This) SelfRefCpuMethod) SelfRefCpuMethod {
            const reg: u3 = @intCast(self.reg.ir & 0b0000_0_111);
            const reg_ptr = self.ptrReg8Bit(reg);
            self.reg.wz.lo = reg_ptr.read();

            if (reg_ptr == .mem_ref) {
                return SelfRefCpuMethod.init(next);
            } else {
                return next(self);
            }
        }

        fn doAdd(self: *This) SelfRefCpuMethod {
            const with_carry: u1 = @intCast((self.reg.ir & 0b0000_1_000) >> 3);
            self.reg.af.add(self.reg.wz.lo, with_carry);
            return self.fetchOpcode();
        }

        fn doSub(self: *This) SelfRefCpuMethod {
            const with_carry: u1 = @intCast((self.reg.ir & 0b0000_1_000) >> 3);
            self.reg.af.sub(self.reg.wz.lo, with_carry);
            return self.fetchOpcode();
        }

        fn doCmp(self: *This) SelfRefCpuMethod {
            const a = self.reg.af.hi;
            self.reg.af.sub(self.reg.wz.lo, 0);
            self.reg.af.hi = a;
            return self.fetchOpcode();
        }

        fn doAnd(self: *This) SelfRefCpuMethod {
            self.reg.af.and_(self.reg.wz.lo);
            return self.fetchOpcode();
        }

        fn doOr(self: *This) SelfRefCpuMethod {
            self.reg.af.or_(self.reg.wz.lo);
            return self.fetchOpcode();
        }

        fn doXor(self: *This) SelfRefCpuMethod {
            self.reg.af.xor(self.reg.wz.lo);
            return self.fetchOpcode();
        }

        fn doIncDecRegister(self: *This) SelfRefCpuMethod {
            var val = self.next_op_2.resolve(.from_8bit).read();
            if (self.reg.ir & 0b00_000_001 == 0) {
                val = self.reg.af.inc(val);
            } else {
                val = self.reg.af.dec(val);
            }
            self.next_op_1.resolve(.to_8bit).write(val);

            if (self.next_op_1.resolve(.to_8bit) == .mem_ref) {
                return SelfRefCpuMethod.init(This.fetchOpcode);
            } else {
                return self.fetchOpcode();
            }
        }

        fn addToStackPointerRelativeHighByte(self: *This) SelfRefCpuMethod {
            self.reg.wz.hi = self.reg.af.addAdj(self.reg.sp.hi, self.next_op_1.resolve(.aux_intermediate));
            self.next_op_1.set(.{ .ptr_reg_16bit = &self.reg.sp });
            return SelfRefCpuMethod.init(This.loadTempRegisterTo16BitRegister);
        }

        fn jumpRelativeConditionalDoRelative(self: *This) SelfRefCpuMethod {
            const res = AluRegister.addInterpretSignedNoFlags(self.reg.pc, self.reg.wz.lo);
            self.reg.wz.setAll(res);
            self.next_op_1.set(.{ .ptr_reg_16bit = &self.reg.wz });
            return SelfRefCpuMethod.init(This.jumpToRegister);
        }

        fn jumpToRegister(self: *This) SelfRefCpuMethod {
            self.reg.pc = self.next_op_1.resolve(.ptr_reg_16bit).all();
            return self.fetchOpcode();
        }

        fn jumpToRegisterLater(self: *This) SelfRefCpuMethod {
            self.reg.pc = self.next_op_1.resolve(.ptr_reg_16bit).all();
            if (self.next_op_2.resolve(.jump_sets_ime)) {
                self.reg.ime = 1;
            }
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn returnFirstByte(self: *This) SelfRefCpuMethod {
            self.reg.wz.lo = self.mmu.read(self.reg.sp.all());
            return self.incrementSPAndContinue(This.returnSecondByte);
        }

        fn returnSecondByte(self: *This) SelfRefCpuMethod {
            self.reg.wz.hi = self.mmu.read(self.reg.sp.all());
            self.next_op_1.set(.{ .ptr_reg_16bit = &self.reg.wz });
            return self.incrementSPAndContinue(This.jumpToRegisterLater);
        }

        fn restartStoreFirstByte(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), @intCast((self.reg.pc & 0xFF00) >> 8));
            return self.decrementSPAndContinue(This.restartStoreSecondByteAndJump);
        }

        fn restartStoreSecondByteAndJump(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), @intCast(self.reg.pc & 0x00FF));
            self.reg.pc = (self.reg.ir & 0b00_111_000) >> 3;
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn pushProgramCounterAndJump(self: *This) SelfRefCpuMethod {
            return self.decrementSPAndContinue(This.pushProgramCounterHighByteAndJump);
        }

        fn pushProgramCounterHighByteAndJump(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), @intCast((self.reg.pc & 0xFF00) >> 8));
            return self.decrementSPAndContinue(This.pushProgramCounterLowByteAndJump);
        }

        fn pushProgramCounterLowByteAndJump(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), @intCast(self.reg.pc & 0x00FF));
            return self.loadTempRegisterToProgramCounterAndFetchLater();
        }

        fn extendedAluOpOnMemory(self: *This) SelfRefCpuMethod {
            const res = self.next_op_1.resolve(.next_alu_op)(&self.reg.af, self.reg.wz.lo);
            self.next_op_3.resolve(.extended_alu_op_target).write(res);
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn extendedAluOpOnMemoryBitsTest(self: *This) SelfRefCpuMethod {
            self.next_op_1.resolve(.next_alu_op_bit_test)(&self.reg.af, self.reg.wz.lo, self.next_op_2.resolve(.bit_idx));
            return self.fetchOpcode();
        }

        fn extendedAluOpOnMemoryBits(self: *This) SelfRefCpuMethod {
            const res = self.next_op_1.resolve(.next_alu_op_bit)(self.reg.wz.lo, self.next_op_2.resolve(.bit_idx));
            self.next_op_3.resolve(.extended_alu_op_target).write(res);
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        fn decrementSPForIRQ(self: *This) SelfRefCpuMethod {
            return self.decrementSPAndContinue(This.pushPCHighForIRQ);
        }

        fn pushPCHighForIRQ(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), @intCast((self.reg.pc & 0xFF00) >> 8));
            return self.decrementSPAndContinue(This.pushPCLowAndStartIRQ);
        }

        fn pushPCLowAndStartIRQ(self: *This) SelfRefCpuMethod {
            self.mmu.write(self.reg.sp.all(), @intCast(self.reg.pc & 0x00FF));
            const kind = self.intr.pending().?;
            const addr = interrupt_vectors[kind.asOffset()];
            self.intr.acknowledge(kind);
            self.reg.ime = 0;
            self.reg.pc = addr;
            return SelfRefCpuMethod.init(This.fetchOpcode);
        }

        // REFERENCES //

        fn ptrReg8Bit(self: *This, idx: u3) MemoryReference {
            return switch (idx) {
                0b000 => MemoryReference.fromPointer(&self.reg.bc.hi),
                0b001 => MemoryReference.fromPointer(&self.reg.bc.lo),
                0b010 => MemoryReference.fromPointer(&self.reg.de.hi),
                0b011 => MemoryReference.fromPointer(&self.reg.de.lo),
                0b100 => MemoryReference.fromPointer(&self.reg.hl.hi),
                0b101 => MemoryReference.fromPointer(&self.reg.hl.lo),
                0b110 => MemoryReference.fromMemory(self.mmu, self.reg.hl.all()),
                0b111 => MemoryReference.fromPointer(&self.reg.af.hi),
            };
        }

        fn ptrReg16Bit(self: *This, idx: u2) *WideRegister {
            return switch (idx) {
                0b00 => &self.reg.bc,
                0b01 => &self.reg.de,
                0b10 => &self.reg.hl,
                0b11 => &self.reg.sp,
            };
        }

        fn ptrRegStack(self: *This, idx: u2) StackRegister {
            return switch (idx) {
                0b00 => StackRegister{ .WideRegister = &self.reg.bc },
                0b01 => StackRegister{ .WideRegister = &self.reg.de },
                0b10 => StackRegister{ .WideRegister = &self.reg.hl },
                0b11 => StackRegister{ .AluRegister = &self.reg.af },
            };
        }
    };
}

pub fn MockCpu(Mmu: type) type {
    return struct {
        const This = @This();

        reg: struct {
            pc: u16 = 0,
        } = .{},
        flags: struct {
            illegal: bool = false,
            breakpoint: bool = false,
        } = .{},
        mmu: *Mmu,

        pub fn init(mmu: *Mmu) This {
            return This{
                .mmu = mmu,
            };
        }

        pub fn isInstructionBoundary(_: *This) bool {
            return true;
        }

        pub fn clearBreakpoint(_: *This) void {}

        pub fn tick(_: *This) void {}
    };
}

const TestContainer = @import("../dependency_container.zig").Container(.{
    .interrupt = .mock,
    .cpu_mmu = .mock,
});

test "Cpu: ptrReg8Bit maps correctly" {
    var container = TestContainer.init();
    var cpu = container.get_cpu();

    cpu.reg.bc.hi = 0x10;
    cpu.reg.bc.lo = 0x11;
    cpu.reg.de.hi = 0x12;
    cpu.reg.de.lo = 0x13;
    cpu.reg.hl.hi = 0x14;
    cpu.reg.hl.lo = 0x15;
    cpu.reg.af.hi = 0x16;

    try std.testing.expectEqual(@as(u8, 0x10), cpu.ptrReg8Bit(0b000).read());
    try std.testing.expectEqual(@as(u8, 0x11), cpu.ptrReg8Bit(0b001).read());
    try std.testing.expectEqual(@as(u8, 0x12), cpu.ptrReg8Bit(0b010).read());
    try std.testing.expectEqual(@as(u8, 0x13), cpu.ptrReg8Bit(0b011).read());
    try std.testing.expectEqual(@as(u8, 0x14), cpu.ptrReg8Bit(0b100).read());
    try std.testing.expectEqual(@as(u8, 0x15), cpu.ptrReg8Bit(0b101).read());
    try std.testing.expectEqual(@as(u8, 0x16), cpu.ptrReg8Bit(0b111).read());

    // For 0b110 (indirect HL), confirm it returns the expected memory reference address
    cpu.reg.hl.hi = 0x12;
    cpu.reg.hl.lo = 0x34;
    const ref = cpu.ptrReg8Bit(0b110);
    try std.testing.expectEqual(@as(u16, 0x1234), ref.mem_ref.addr);
}

test "Cpu: ptrReg16Bit maps correctly" {
    var container = TestContainer.init();
    var cpu = container.get_cpu();

    cpu.reg.bc.setAll(0x1111);
    cpu.reg.de.setAll(0x2222);
    cpu.reg.hl.setAll(0x3333);
    cpu.reg.sp.setAll(0x4444);

    try std.testing.expectEqual(@as(u16, 0x1111), cpu.ptrReg16Bit(0b00).all());
    try std.testing.expectEqual(@as(u16, 0x2222), cpu.ptrReg16Bit(0b01).all());
    try std.testing.expectEqual(@as(u16, 0x3333), cpu.ptrReg16Bit(0b10).all());
    try std.testing.expectEqual(@as(u16, 0x4444), cpu.ptrReg16Bit(0b11).all());
}

test "Cpu: ptrRegStack maps correctly" {
    var container = TestContainer.init();
    var cpu = container.get_cpu();

    cpu.reg.bc.setAll(0xAAAA);
    cpu.reg.de.setAll(0xBBBB);
    cpu.reg.hl.setAll(0xCCCC);
    cpu.reg.af.setAll(0xDDDD);

    const bc = cpu.ptrRegStack(0b00);
    const de = cpu.ptrRegStack(0b01);
    const hl = cpu.ptrRegStack(0b10);
    const af = cpu.ptrRegStack(0b11);

    try std.testing.expectEqual(@as(u16, 0xAAAA), bc.all());
    try std.testing.expectEqual(@as(u16, 0xBBBB), de.all());
    try std.testing.expectEqual(@as(u16, 0xCCCC), hl.all());
    try std.testing.expectEqual(@as(u16, 0xDDDD), af.all());
}
