const std = @import("std");

pub const ContainerConfig = struct {
    joypad_backend: enum {
        mock,
        nil,
    } = .nil,
    audio_backend: enum {
        wav,
        nil,
    } = .nil,
    video_backend: enum {
        gif,
        nil,
    } = .nil,
    scheduler: enum {
        real,
        mock,
    } = .real,
    cartridge: enum {
        real,
        real_nowarn,
        mock,
        dummy,
    } = .real,
    joypad: enum {
        real,
        dummy,
    } = .real,
    serial: enum {
        real,
        dummy,
    } = .real,
    timer: enum {
        real,
        dummy,
    } = .real,
    interrupt: enum {
        real,
        mock,
        dummy,
    } = .real,
    apu: enum {
        real,
        mock,
        dummy,
    } = .real,
    ppu: enum {
        real,
        real_nowarn,
        dummy,
    } = .real,
    oam_dma: enum {
        real,
        dummy,
    } = .real,
    mmio: enum {
        real,
        dummy,
    } = .real,
    cpu_mmu: enum {
        real,
        real_nowarn,
        mock,
        dummy,
    } = .real,
    ppu_mmu: enum {
        real,
        real_nowarn,
        mock,
        dummy,
    } = .real,
    oam_dma_mmu: enum {
        real,
        real_nowarn,
        mock,
        dummy,
    } = .real,
    cpu: enum {
        real,
        real_nowarn,
        mock,
    } = .real,
    debugger: enum {
        real,
        mock,
    } = .real,
};

pub fn Container(comptime cfg: ContainerConfig) type {
    const cartridge = @import("core/cartridge.zig");
    const scheduler = @import("core/serial/scheduler.zig"); // TODO: ugly, should be more tightly coupled to serial since only it uses it
    const interrupt = @import("core/interrupt.zig");
    const mmio = @import("core/mmu/mmio.zig"); // TODO: ugly, maybe mmu should own mmio directly
    const mmu = @import("core/mmu.zig");
    const cpu = @import("core/cpu.zig");
    const apu = @import("core/apu.zig");
    const timer = @import("core/timer.zig");
    const ppu = @import("core/ppu.zig");
    const debugger = @import("core/debugger.zig");
    const emulator = @import("core/emulator.zig");
    const joypad = @import("core/joypad.zig");
    const serial = @import("core/serial.zig");
    const oam_dma = @import("core/oam_dma.zig");

    const Dummy = mmu.Dummy(false);
    const DummyWithTickArgument = mmu.Dummy(true);

    const c_InternalMemory = @import("core/mmu/InternalMemory.zig");

    const c_JoypadBackend = switch (cfg.joypad_backend) {
        .nil => @import("backends/joypad/Null.zig"),
        .mock => @import("backends/joypad/Mock.zig"),
    };

    const c_AudioBackend = switch (cfg.audio_backend) {
        .wav => @import("backends/audio/Wav.zig"),
        .nil => @import("backends/audio/Null.zig"),
    };

    const c_VideoBackend = switch (cfg.video_backend) {
        .gif => @import("backends/video/Gif.zig"),
        .nil => @import("backends/video/Null.zig"),
    };

    const c_Scheduler = switch (cfg.scheduler) {
        .mock => scheduler.MockScheduler,
        .real => scheduler.Scheduler,
    };

    const c_Cartridge = switch (cfg.cartridge) {
        .dummy => Dummy,
        .mock => cartridge.MockCartridge,
        .real_nowarn => cartridge.Cartridge(false),
        .real => cartridge.Cartridge(true),
    };

    const c_Interrupt = switch (cfg.interrupt) {
        .real => interrupt.Interrupt,
        .mock => interrupt.MockInterrupt,
        .dummy => Dummy,
    };

    const c_Joypad = switch (cfg.joypad) {
        .real => joypad.Joypad(c_Interrupt, c_JoypadBackend),
        .dummy => Dummy,
    };

    const c_Serial = switch (cfg.serial) {
        .real => serial.Serial(c_Scheduler, c_Interrupt),
        .dummy => Dummy,
    };

    const c_Apu = switch (cfg.apu) {
        .real => apu.Apu(c_AudioBackend),
        .mock => apu.MockApu(c_AudioBackend),
        .dummy => Dummy,
    };

    const c_Timer = switch (cfg.timer) {
        .real => timer.Timer(c_Apu, c_Interrupt),
        .dummy => Dummy,
    };

    const c_OamDmaMmu = switch (cfg.oam_dma_mmu) {
        .real => mmu.OamDmaMmu(c_Cartridge, c_InternalMemory, true),
        .real_nowarn => mmu.OamDmaMmu(c_Cartridge, c_InternalMemory, false),
        .mock => mmu.MockMmu,
        .dummy => Dummy,
    };

    const c_PpuMmu = switch (cfg.ppu_mmu) {
        .real => mmu.PpuMmu(c_OamDmaMmu, c_InternalMemory, true),
        .real_nowarn => mmu.PpuMmu(c_OamDmaMmu, c_InternalMemory, false),
        .mock => mmu.MockMmu,
        .dummy => Dummy,
    };

    const c_Ppu = switch (cfg.ppu) {
        .real => ppu.Ppu(c_VideoBackend, c_Interrupt, c_PpuMmu, true),
        .real_nowarn => ppu.Ppu(c_VideoBackend, c_Interrupt, c_PpuMmu, false),
        .dummy => DummyWithTickArgument,
    };

    const c_OamDma = switch (cfg.oam_dma) {
        .real => oam_dma.OamDma(c_OamDmaMmu),
        .dummy => Dummy,
    };

    const c_Mmio = switch (cfg.mmio) {
        .real => mmio.Mmio(c_Joypad, c_Serial, c_Timer, c_Interrupt, c_Apu, c_Ppu, c_OamDma),
        .dummy => Dummy,
    };

    const c_CpuMmu = switch (cfg.cpu_mmu) {
        .real => mmu.CpuMmu(c_PpuMmu, c_OamDmaMmu, c_Cartridge, c_InternalMemory, c_Mmio, true),
        .real_nowarn => mmu.CpuMmu(c_PpuMmu, c_OamDmaMmu, c_Cartridge, c_InternalMemory, c_Mmio, false),
        .mock => mmu.MockMmu,
        .dummy => Dummy,
    };

    const c_Cpu = switch (cfg.cpu) {
        .real => cpu.Cpu(c_CpuMmu, c_Interrupt, true),
        .real_nowarn => cpu.Cpu(c_CpuMmu, c_Interrupt, false),
        .mock => cpu.MockCpu(c_CpuMmu),
    };

    const c_Debugger = switch (cfg.debugger) {
        .real => debugger.Debugger(c_Cpu, c_CpuMmu),
        .mock => debugger.MockDebugger,
    };

    const c_Emulator = emulator.Emulator(c_Cpu, c_CpuMmu, c_Apu, c_Ppu, c_Timer, c_Scheduler, c_Joypad, c_Debugger);

    return struct {
        const This = @This();

        pub const InternalMemory = c_InternalMemory;
        pub const JoypadBackend = c_JoypadBackend;
        pub const AudioBackend = c_AudioBackend;
        pub const VideoBackend = c_VideoBackend;
        pub const Scheduler = c_Scheduler;
        pub const Cartridge = c_Cartridge;
        pub const Interrupt = c_Interrupt;
        pub const Joypad = c_Joypad;
        pub const Serial = c_Serial;
        pub const Apu = c_Apu;
        pub const Timer = c_Timer;
        pub const Ppu = c_Ppu;
        pub const OamDma = c_OamDma;
        pub const Mmio = c_Mmio;
        pub const CpuMmu = c_CpuMmu;
        pub const PpuMmu = c_PpuMmu;
        pub const OamDmaMmu = c_OamDmaMmu;
        pub const Cpu = c_Cpu;
        pub const Debugger = c_Debugger;
        pub const Emulator = c_Emulator;

        internal_memory: ?InternalMemory = null,
        joypad_backend: ?JoypadBackend = null,
        audio_backend: ?AudioBackend = null,
        video_backend: ?VideoBackend = null,
        scheduler: ?Scheduler = null,
        cartridge: ?Cartridge = null,
        interrupt: ?Interrupt = null,
        joypad: ?Joypad = null,
        serial: ?Serial = null,
        apu: ?Apu = null,
        timer: ?Timer = null,
        ppu: ?Ppu = null,
        oam_dma: ?OamDma = null,
        mmio: ?Mmio = null,
        cpu_mmu: ?CpuMmu = null,
        ppu_mmu: ?PpuMmu = null,
        oam_dma_mmu: ?OamDmaMmu = null,
        cpu: ?Cpu = null,
        debugger: ?Debugger = null,
        emulator: ?Emulator = null,

        /// The lifetimes of all created objects depend on the lifetime of this one.
        pub fn init() This {
            return This{};
        }

        fn get_or_make(T: type, comptime what: []const u8, inst: *This) *T {
            if (@field(inst, what) == null) {
                @field(inst, what) = @field(This, std.fmt.comptimePrint("make_{s}", .{what}))(inst);
            }
            return &@field(inst, what).?;
        }

        fn make_internal_memory(_: *This) InternalMemory {
            return InternalMemory.init();
        }

        fn make_joypad_backend(_: *This) JoypadBackend {
            return switch (cfg.joypad_backend) {
                .nil => JoypadBackend.init(),
                .mock => JoypadBackend.init(),
            };
        }

        fn make_audio_backend(_: *This) AudioBackend {
            return switch (cfg.audio_backend) {
                .nil => AudioBackend.init(),
                .wav => AudioBackend.init(),
            };
        }

        fn make_video_backend(_: *This) VideoBackend {
            return switch (cfg.video_backend) {
                .nil => VideoBackend.init(),
                .gif => VideoBackend.init(),
            };
        }

        fn make_scheduler(_: *This) Scheduler {
            return switch (cfg.scheduler) {
                .real => Scheduler.init(),
                .mock => Scheduler{},
            };
        }

        fn make_cartridge(_: *This) Cartridge {
            return switch (cfg.cartridge) {
                .real => Cartridge.init(),
                .real_nowarn => Cartridge.init(),
                .mock => Cartridge{},
                .dummy => Cartridge{},
            };
        }

        fn make_interrupt(_: *This) Interrupt {
            return switch (cfg.interrupt) {
                .real => Interrupt.init(),
                .mock => Interrupt.init(),
                .dummy => Dummy{},
            };
        }

        fn make_joypad(self: *This) Joypad {
            return switch (cfg.joypad) {
                .real => Joypad.init(self.get_interrupt(), self.get_joypad_backend()),
                .dummy => Dummy{},
            };
        }

        fn make_serial(self: *This) Serial {
            return switch (cfg.serial) {
                .real => Serial.init(self.get_scheduler(), self.get_interrupt()),
                .dummy => Dummy{},
            };
        }

        fn make_apu(self: *This) Apu {
            return switch (cfg.apu) {
                .real => Apu.init(self.get_audio_backend()),
                .mock => Apu.init(self.get_audio_backend()),
                .dummy => Dummy{},
            };
        }

        fn make_timer(self: *This) Timer {
            return switch (cfg.timer) {
                .real => Timer.init(self.get_apu(), self.get_interrupt()),
                .dummy => Dummy{},
            };
        }

        fn make_ppu(self: *This) Ppu {
            return switch (cfg.ppu) {
                .real => Ppu.init(self.get_video_backend(), self.get_interrupt(), self.get_ppu_mmu()),
                .real_nowarn => Ppu.init(self.get_video_backend(), self.get_interrupt(), self.get_ppu_mmu()),
                .dummy => DummyWithTickArgument{},
            };
        }

        fn make_oam_dma(self: *This) OamDma {
            return switch (cfg.oam_dma) {
                .real => OamDma.init(self.get_oam_dma_mmu()),
                .dummy => Dummy{},
            };
        }

        fn make_mmio(self: *This) Mmio {
            return switch (cfg.mmio) {
                .real => Mmio.init(
                    self.get_joypad(),
                    self.get_serial(),
                    self.get_timer(),
                    self.get_interrupt(),
                    self.get_apu(),
                    self.get_ppu(),
                    self.get_oam_dma(),
                ),
                .dummy => Dummy{},
            };
        }

        fn make_cpu_mmu(self: *This) CpuMmu {
            return switch (cfg.cpu_mmu) {
                .real, .real_nowarn => CpuMmu.init(
                    self.get_ppu_mmu(),
                    self.get_oam_dma_mmu(),
                    self.get_cartridge(),
                    self.get_internal_memory(),
                    self.get_mmio(),
                ),
                .mock => CpuMmu{},
                .dummy => Dummy{},
            };
        }

        fn make_ppu_mmu(self: *This) PpuMmu {
            return switch (cfg.ppu_mmu) {
                .real, .real_nowarn => PpuMmu.init(
                    self.get_oam_dma_mmu(),
                    self.get_internal_memory(),
                ),
                .mock => PpuMmu{},
                .dummy => Dummy{},
            };
        }

        fn make_oam_dma_mmu(self: *This) OamDmaMmu {
            return switch (cfg.oam_dma_mmu) {
                .real, .real_nowarn => OamDmaMmu.init(
                    self.get_cartridge(),
                    self.get_internal_memory(),
                ),
                .mock => OamDmaMmu{},
                .dummy => Dummy{},
            };
        }

        fn make_cpu(self: *This) Cpu {
            return switch (cfg.cpu) {
                .real => Cpu.init(self.get_cpu_mmu(), self.get_interrupt()),
                .real_nowarn => Cpu.init(self.get_cpu_mmu(), self.get_interrupt()),
                .mock => Cpu.init(self.get_cpu_mmu()),
            };
        }

        fn make_debugger(self: *This) Debugger {
            return switch (cfg.debugger) {
                .real => Debugger.init(self.get_cpu(), self.get_cpu_mmu()),
                .mock => Debugger{},
            };
        }

        fn make_emulator(self: *This) Emulator {
            return Emulator.init(self.get_cpu(), self.get_apu(), self.get_ppu(), self.get_timer(), self.get_scheduler(), self.get_joypad(), self.get_debugger());
        }

        pub fn get_internal_memory(self: *This) *InternalMemory {
            return get_or_make(InternalMemory, "internal_memory", self);
        }

        pub fn get_joypad_backend(self: *This) *JoypadBackend {
            return get_or_make(JoypadBackend, "joypad_backend", self);
        }

        pub fn get_audio_backend(self: *This) *AudioBackend {
            return get_or_make(AudioBackend, "audio_backend", self);
        }

        pub fn get_video_backend(self: *This) *VideoBackend {
            return get_or_make(VideoBackend, "video_backend", self);
        }

        pub fn get_scheduler(self: *This) *Scheduler {
            return get_or_make(Scheduler, "scheduler", self);
        }

        pub fn get_cartridge(self: *This) *Cartridge {
            return get_or_make(Cartridge, "cartridge", self);
        }

        pub fn get_interrupt(self: *This) *Interrupt {
            return get_or_make(Interrupt, "interrupt", self);
        }

        pub fn get_joypad(self: *This) *Joypad {
            return get_or_make(Joypad, "joypad", self);
        }

        pub fn get_serial(self: *This) *Serial {
            return get_or_make(Serial, "serial", self);
        }

        pub fn get_apu(self: *This) *Apu {
            return get_or_make(Apu, "apu", self);
        }

        pub fn get_timer(self: *This) *Timer {
            return get_or_make(Timer, "timer", self);
        }

        pub fn get_ppu(self: *This) *Ppu {
            return get_or_make(Ppu, "ppu", self);
        }

        pub fn get_oam_dma(self: *This) *OamDma {
            return get_or_make(OamDma, "oam_dma", self);
        }

        pub fn get_mmio(self: *This) *Mmio {
            return get_or_make(Mmio, "mmio", self);
        }

        pub fn get_cpu_mmu(self: *This) *CpuMmu {
            return get_or_make(CpuMmu, "cpu_mmu", self);
        }

        pub fn get_ppu_mmu(self: *This) *PpuMmu {
            return get_or_make(PpuMmu, "ppu_mmu", self);
        }

        pub fn get_oam_dma_mmu(self: *This) *OamDmaMmu {
            return get_or_make(OamDmaMmu, "oam_dma_mmu", self);
        }

        pub fn get_cpu(self: *This) *Cpu {
            return get_or_make(Cpu, "cpu", self);
        }

        pub fn get_debugger(self: *This) *Debugger {
            return get_or_make(Debugger, "debugger", self);
        }

        pub fn get_emulator(self: *This) *Emulator {
            return get_or_make(Emulator, "emulator", self);
        }
    };
}
