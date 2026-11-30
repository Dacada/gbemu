pub fn FrameBuffer(width: comptime_int, height: comptime_int) type {
    return struct {
        const This = @This();

        pub const PixelArray = [width * height]u2;

        pixels: PixelArray = undefined,
        current: usize = 0,

        pub fn push(self: *This, pixel: u2) bool {
            self.pixels[self.current] = pixel;
            self.current += 1;
            return self.current == self.pixels.len;
        }

        pub fn reset(self: *This) void {
            self.current = 0;
        }
    };
}
