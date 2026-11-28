pub fn FrameBuffer(width: comptime_int, height: comptime_int) type {
    if (width != 160 or height != 144) {
        @compileError("This has NOT been tested for anything other than the GB resolution");
    }

    return struct {
        const This = @This();

        pub const PixelArray = [width * height / 2]u8;
        pub const WIDTH = width;
        pub const HEIGHT = height;

        pixels: PixelArray = undefined,
        current: usize = 0,

        pub fn push(self: *This, pixel: u4) bool {
            const idx = self.current / 2;
            const first = self.current % 2 == 0;

            if (first) {
                self.pixels[idx] = 0;
            } else {
                self.pixels[idx] <<= 4;
            }

            self.pixels[idx] |= pixel;

            self.current += 1;

            return self.current / 2 >= self.pixels.len;
        }

        pub fn reset(self: *This) void {
            self.current = 0;
        }
    };
}
