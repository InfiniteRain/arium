const std = @import("std");
const assert = std.debug.assert;
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;
const math = std.math;

const limits = @import("limits.zig");
const Span = @import("span.zig").Span;

const Module = @This();

strings: ArrayList(u8),
constants: ArrayList(ConstantValue),
fns: ArrayList(u32),
code: ArrayList(u8),
locs: ArrayList(Span(u8)),
main: ?u64,

pub const ConstantValue = union(enum) {
    int: i64,
    float: f64,
    bool: bool,
    @"fn": u64, // todo: make it point to the address of the fn_area
    string: Span(u8),
};

pub const OpCode = enum(u8) {
    constant_u8,
    constant_u16,
    constant_int_n1,
    constant_int_0,
    constant_int_1,
    constant_int_2,
    constant_int_3,
    constant_int_4,
    constant_int_5,
    constant_float_0,
    constant_float_1,
    constant_float_2,

    store_local_u8,
    store_local_0,
    store_local_1,
    store_local_2,
    store_local_3,
    store_local_4,
    load_local_u8,
    load_local_0,
    load_local_1,
    load_local_2,
    load_local_3,
    load_local_4,

    negate_bool,
    negate_int,
    negate_float,
    add_int,
    add_float,
    subtract_int,
    subtract_float,
    multiply_int,
    multiply_float,
    divide_int,
    divide_float,

    concat,

    compare_int,
    compare_float,
    compare_fn,
    compare_object,
    if_equal,
    if_not_equal,
    if_greater,
    if_greater_equal,
    if_less,
    if_less_equal,
    if_true,
    if_false,
    jump,
    negative_jump,

    assert,
    print_unit,
    print_int,
    print_float,
    print_bool,
    print_fn,
    print_object,
    call,
    @"return",
    pop,
    _,
};

pub const FnKind = enum {
    main,
    secondary,
};

pub const empty: Module = .{
    .strings = .empty,
    .constants = .empty,
    .fns = .empty,
    .code = .empty,
    .locs = .empty,
    .main = 0,
};

pub fn deinit(self: *Module, allocator: Allocator) void {
    self.strings.deinit(allocator);
    self.constants.deinit(allocator);
    self.fns.deinit(allocator);
    self.code.deinit(allocator);
    self.locs.deinit(allocator);
}

pub fn writeStringSpan(
    self: *Module,
    allocator: Allocator,
    string: []const u8,
) Allocator.Error!Span(u8) {
    const string_top = self.strings.items.len;

    try self.strings.appendSlice(allocator, string);

    return .init(string_top, self.strings.items.len);
}

pub fn writeConstant(
    self: *Module,
    allocator: Allocator,
    constant: ConstantValue,
) (error{TooManyConstants} || Allocator.Error)!usize {
    if (self.constants.items.len == limits.max_constants) {
        return error.TooManyConstants;
    }

    try self.constants.append(allocator, constant);

    return self.constants.items.len - 1;
}

pub fn writeFn(
    self: *Module,
    allocator: Allocator,
    id: u64,
    locals_count: u32,
    body: []const u8,
    locs: []const Span(u8),
    fn_kind: FnKind,
) (Allocator.Error || error{BodyTooBig})!void {
    assert(body.len == locs.len);

    if (body.len > math.maxInt(u32)) {
        return error.BodyTooBig;
    }

    const locals_count_bytes: [4]u8 = @bitCast(locals_count);
    const len: u32 = @intCast(body.len);
    const size_bytes: [4]u8 = @bitCast(len);
    const top = self.code.items.len;
    const additional_capacity =
        @sizeOf(@TypeOf(locals_count_bytes)) +
        @sizeOf(@TypeOf(size_bytes)) +
        body.len;

    if (fn_kind == .main) {
        self.main = id;
    }

    try self.code.ensureUnusedCapacity(allocator, additional_capacity);
    try self.locs.ensureUnusedCapacity(allocator, additional_capacity);

    self.code.appendSliceAssumeCapacity(&(locals_count_bytes ++ size_bytes));
    self.code.appendSliceAssumeCapacity(body);

    self.locs.appendSliceAssumeCapacity(&(@as([8]Span(u8), @splat(.zero))));
    self.locs.appendSliceAssumeCapacity(locs);

    try self.fns.ensureTotalCapacity(allocator, id + 1);

    if (self.fns.items.len < id + 1) {
        self.fns.items.len = id + 1;
    }

    self.fns.items[id] = @intCast(top);
}
