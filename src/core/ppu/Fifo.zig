const Pixel = @import("structs.zig").Pixel;

const This = @This();

const SIZE: u8 = 8;
const MASK: u8 = SIZE - 1;

elements: [SIZE]Pixel,
head: u8,
tail: u8,

pub inline fn init() This {
    var self: This = undefined;
    self.reset();
    return self;
}

pub inline fn reset(self: *This) void {
    self.head = 0;
    self.tail = 0;
}

inline fn size(self: This) u8 {
    return self.tail -% self.head;
}

pub inline fn empty(self: This) bool {
    return self.tail == self.head;
}

inline fn full(self: This) bool {
    return self.size() == SIZE;
}

inline fn push(self: *This, val: Pixel) void {
    if (self.full()) {
        @panic("attempt to push to full fifo");
    }

    self.elements[self.tail & MASK] = val;
    self.tail +%= 1;
}

inline fn at(self: *This, idx: u8) *Pixel {
    if (idx >= self.size()) {
        @panic("attempt to index fifo with invalid size");
    }

    return &self.elements[(self.head +% idx) & MASK];
}

pub inline fn pop(self: *This) Pixel {
    if (self.empty()) {
        @panic("attempt to pop from empty fifo");
    }

    const val = self.elements[self.head & MASK];
    self.head +%= 1;
    return val;
}
