pub fn FrameBuffer(width: comptime_int, height: comptime_int) type {
    return struct {
        const This = @This();

        pub const PixelArray = [width * height]u2;

        pixels: PixelArray = undefined,
        current: usize = 0,

        pub fn push(self: *This, pixel: u2) void {
            self.pixels[self.current] = pixel;
            self.current += 1;
        }

        pub fn reset(self: *This) void {
            self.current = 0;
        }

        pub fn full(self: *This) bool {
            return self.current == self.pixels.len;
        }
    };
}
