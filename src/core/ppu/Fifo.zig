const Pixel = @import("types.zig").Pixel;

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

pub inline fn size(self: This) u8 {
    return self.tail -% self.head;
}

pub inline fn empty(self: This) bool {
    return self.tail == self.head;
}

inline fn full(self: This) bool {
    return self.size() == SIZE;
}

pub inline fn push(self: *This, val: Pixel) void {
    if (self.full()) {
        @panic("attempt to push to full fifo");
    }

    self.elements[self.tail & MASK] = val;
    self.tail +%= 1;
}

pub inline fn at(self: *This, idx: u8) *Pixel {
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

const testing = @import("std").testing;

fn pixel(val: u4) Pixel {
    return @bitCast(val);
}

test "init" {
    const fifo = This.init();

    try testing.expect(fifo.empty());
    try testing.expect(!fifo.full());
    try testing.expectEqual(@as(u8, 0), fifo.size());
}

test "push" {
    var fifo = This.init();

    fifo.push(pixel(1));

    try testing.expect(!fifo.empty());
    try testing.expectEqual(@as(u8, 1), fifo.size());
    try testing.expectEqual(pixel(1), fifo.at(0).*);
}

test "pop" {
    var fifo = This.init();

    fifo.push(pixel(1));

    try testing.expectEqual(pixel(1), fifo.pop());
    try testing.expect(fifo.empty());
}

test "fifo order" {
    var fifo = This.init();

    for (0..SIZE) |i| {
        fifo.push(pixel(@intCast(i)));
    }

    for (0..SIZE) |i| {
        try testing.expectEqual(pixel(@intCast(i)), fifo.pop());
    }

    try testing.expect(fifo.empty());
}

test "full" {
    var fifo = This.init();

    for (0..SIZE) |_| {
        try testing.expect(!fifo.full());
        fifo.push(pixel(0));
    }

    try testing.expect(fifo.full());
    try testing.expectEqual(SIZE, fifo.size());

    _ = fifo.pop();

    try testing.expect(!fifo.full());
}

test "at" {
    var fifo = This.init();

    fifo.push(pixel(1));
    fifo.push(pixel(2));
    fifo.push(pixel(3));

    _ = fifo.pop();

    try testing.expectEqual(pixel(2), fifo.at(0).*);
    try testing.expectEqual(pixel(3), fifo.at(1).*);
    try testing.expectEqual(@as(u8, 2), fifo.size());
}

test "at mutation" {
    var fifo = This.init();

    fifo.push(pixel(1));
    fifo.at(0).* = pixel(2);

    try testing.expectEqual(pixel(2), fifo.pop());
}

test "reset" {
    var fifo = This.init();

    fifo.push(pixel(1));
    fifo.push(pixel(2));
    _ = fifo.pop();

    fifo.reset();

    try testing.expect(fifo.empty());
    try testing.expectEqual(@as(u8, 0), fifo.size());

    fifo.push(pixel(3));

    try testing.expectEqual(pixel(3), fifo.pop());
}

test "buffer wraparound" {
    var fifo = This.init();

    for (0..SIZE) |i| {
        fifo.push(pixel(@intCast(i)));
    }

    for (0..4) |i| {
        try testing.expectEqual(pixel(@intCast(i)), fifo.pop());
    }

    for (8..12) |i| {
        fifo.push(pixel(@intCast(i)));
    }

    try testing.expect(fifo.full());

    for (4..12) |i| {
        try testing.expectEqual(pixel(@intCast(i)), fifo.at(0).*);
        try testing.expectEqual(pixel(@intCast(i)), fifo.pop());
    }

    try testing.expect(fifo.empty());
}

test "counter wraparound" {
    var fifo = This.init();

    for (0..255) |_| {
        fifo.push(pixel(0));
        _ = fifo.pop();
    }

    fifo.push(pixel(1));
    fifo.push(pixel(2));

    try testing.expectEqual(@as(u8, 2), fifo.size());
    try testing.expectEqual(pixel(1), fifo.at(0).*);
    try testing.expectEqual(pixel(2), fifo.at(1).*);
    try testing.expectEqual(pixel(1), fifo.pop());
    try testing.expectEqual(pixel(2), fifo.pop());
    try testing.expect(fifo.empty());
}
