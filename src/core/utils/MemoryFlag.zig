const This = @This();

illegal: bool = false,
uninitialized: bool = false,
bus_contention: bool = false,

pub fn any(self: This) bool {
    return self.illegal or self.uninitialized or self.bus_contention;
}
