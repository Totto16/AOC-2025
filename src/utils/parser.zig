const std = @import("std");
const tty = @import("tty");
const set = @import("set");
const comptime_allocator = @import("comptime_allocator");

pub const ParserError = error{InvalidArgument};

pub fn ParserResult(comptime T: type) type {
    return union(enum) {
        ok: T,
        err: []const u8,

        //TODO:
        //"unable to parse --part command line argument: {s}\n {s}",
    };
}

pub fn ParserFn(comptime T: type) type {
    return union(enum) {
        number: T,
        custom: fn (str: []const u8) ParserError!T,
        custom_advanced: fn (str: []const u8) ParserResult(T),
    };
}

pub fn MappedParserFn(comptime InnerType: type) type {
    return fn (str: []const u8) ParserResult(InnerType);
}

pub fn DescriptionKind(comptime T: type) type {
    return union(enum) {
        flag,
        value: ParserFn(T),
    };
}

pub fn Description(comptime T: type) type {
    return struct {
        name: []const u8,
        //
        long: []const u8,
        short: u8,
        //
        description: []const u8,
        //
        kind: DescriptionKind(T),
    };
}

pub const FlagDescription = Description(bool);

pub fn GenericDescription(comptime InnerType: type) type {
    return struct {
        const Self = @This();

        type: InnerType,
        //
        name: []const u8,
        //
        long: []const u8,
        short: u8,
        //
        description: []const u8,
        //
        parse_and_assign_fn: MappedParserFn(InnerType),

        pub fn isFlag(self: *const Self) bool {
            return self.type == bool;
        }

        pub fn parse(self: *const Self, str: []const u8) ParserResult(InnerType) {
            return self.parse_fn(str);
        }
    };
}

fn SliceWrapper(comptime T: type, comptime AM: comptime_int) type {
    return struct {
        values: [AM]([]const T),
        len: usize,

        const Self = @This();

        pub fn fromArray(array: [AM]([]const T)) Self {
            const length = Self.sumOfSlices(array);

            return .{ .values = array, .len = length };
        }

        fn sumOfSlices(value: [AM]([]const T)) usize {
            var sum: usize = 0;
            for (value) |v| {
                sum += v.len;
            }

            return sum;
        }

        fn eql(self: *const Self, original: []const T) bool {
            if (self.len != original.len) {
                return false;
            }

            var i: usize = 0;
            for (self.values) |value| {
                const current_length = value.len;
                defer i += current_length;

                const arg = original[i .. i + current_length];

                if (!std.mem.eql(T, arg, value)) {
                    return false;
                }
            }

            return true;
        }

        pub fn otherStartsWith(self: *const Self, other: []const T) bool {
            if (other.len < self.len) {
                return false;
            }

            return eql(other[0..self.len]);
        }
    };
}

const IsDescriptionType = union(enum) {
    @"error": []const u8,
    ok,
};

// a hackish way to do this, but it works :)
fn isDescriptionType(comptime @"struct": std.builtin.Type.Struct, comptime struct_type: type) IsDescriptionType {
    if (@"struct".is_tuple) {
        return .{ .@"error" = "Is a tuple" };
    }

    const struct_name: []const u8 = @typeName(struct_type);

    if (!std.mem.startsWith(u8, struct_name, "parser.Description(")) {
        return .{ .@"error" = "Wrong type name (start)" };
    }

    const fields = comptime [_]([]const u8){ "name", "long", "short", "description" };

    comptime var i = 0;
    inline while (i < fields.len) : (i += 1) {
        const field = fields[i];
        if (!@hasField(struct_type, field)) {
            return .{ .@"error" = "Does not have the field '" ++ field ++ "'" };
        }
    }

    return .ok;
}

fn bool_invert(value: bool) bool {
    return !value;
}

fn parse_boolean(str: []const u8) ?bool {
    if (std.mem.eql(str, "true") or std.mem.eql(str, "1") or std.mem.eql(str, "yes")) {
        return true;
    }

    if (std.mem.eql(str, "false") or std.mem.eql(str, "0") or std.mem.eql(str, "no")) {
        return false;
    }

    return null;
}

fn parse_number(comptime T: type, str: []const u8) ParserResult(T) {
    const value: T = std.fmt.parseInt(T, str, 10) catch |err| {
        switch (err) {
            std.fmt.ParseIntError.InvalidCharacter => {
                return ParserResult{ .err = "invalid character" };
            },
            std.fmt.ParseIntError.Overflow => {
                return ParserResult{ .err = "overflow" };
            },
        }
    };

    return ParserResult{ .ok = value };
}

fn GetValueType(comptime object: anytype) type {
    const typ = @TypeOf(object);

    return switch (@typeInfo(typ)) {
        .optional => |info| info.child,
        else => typ,
    };
}

fn GenericDescriptions(comptime T: type) type {
    const info = @typeInfo(T);

    switch (info) {
        .@"struct" => |str| {
            if (str.is_tuple) {
                @compileError("tuple not valid, found: " ++ @typeName(T));
            }

            comptime var fields: [str.fields.len]std.builtin.Type.StructField = undefined;

            inline for (str.fields, 0..) |field, i| {
                const new_type: type = GenericDescription(GetValueType(field.type));

                fields[i] = .{
                    .name = field.name,
                    .type = new_type,
                    .default_value_ptr = null,
                    .is_comptime = false,
                    .alignment = @alignOf(new_type),
                };
            }

            return @Type(std.builtin.Type{
                .@"struct" = std.builtin.Type.Struct{
                    .layout = .auto,
                    .fields = &fields,
                    .decls = &.{},
                    .is_tuple = false,
                },
            });
        },
        else => @compileError("Expected struct, found '" ++ @typeName(T) ++ "'"),
    }
}

pub fn Parser(comptime O: type) type {
    return struct {
        const Self = @This();

        const Options = O;

        descriptions: GenericDescriptions(O),

        pub fn init(descriptions: anytype) Self {

            //TODO: use
            //const allocator = comptime_allocator.comptime_allocator;
            // var names = set.ArraySetManaged([]const u8).init(allocator);
            // var long_names = set.ArraySetManaged([]const u8).init(allocator);
            // var short_names = set.ArraySetManaged(u8).init(allocator);

            // defer long_names.deinit();
            // defer short_names.deinit();
            // defer names.deinit();

            const DescriptionsType = @TypeOf(descriptions);
            const descriptions_type_info = @typeInfo(DescriptionsType);
            if (descriptions_type_info != .@"struct") {
                @compileError("expected tuple or struct argument, found " ++ @typeName(DescriptionsType));
            }

            const fields_info = descriptions_type_info.@"struct".fields;

            var descriptions_object: GenericDescriptions(O) = undefined;

            inline for (fields_info) |field_info| {
                const desc = @field(descriptions, field_info.name);

                const DescriptionType = @TypeOf(desc);
                const description_type_info = @typeInfo(DescriptionType);

                switch (description_type_info) {
                    .@"struct" => |s| {
                        comptime switch (isDescriptionType(s, DescriptionType)) {
                            .@"error" => |err| {
                                @compileError("tuple elements need to be of type Description(T), but got " ++ @typeName(DescriptionType) ++ ": " ++ err);
                            },
                            .ok => {},
                        };
                    },
                    else => {
                        @compileError("tuple elements need to be of type Description(T), but got " ++ @typeName(DescriptionType));
                    },
                }

                //TODO: use
                // if (names.contains(desc.name)) {
                //     std.debug.panic("Name for description is duplicated: {s}", .{desc.name});
                // }

                // _ = names.add(desc.name) catch {
                //     std.debug.panic("OOM", .{});
                // };

                // if (long_names.contains(desc.long)) {
                //     std.debug.panic("Long name for description is duplicated: {s}", .{desc.long});
                // }

                // _ = long_names.add(desc.long) catch {
                //     std.debug.panic("OOM", .{});
                // };

                // if (short_names.contains(desc.short)) {
                //     std.debug.panic("Short name for description is duplicated: {c}", .{desc.short});
                // }

                // _ = short_names.add(desc.short) catch {
                //     std.debug.panic("OOM", .{});
                // };

                const InnerType: type = GetValueType(field_info.type);

                const parse_fn: MappedParserFn(InnerType) = blk: {
                    switch (desc.kind) {
                        .flag => {

                            //TODO: assert that O[name] is a bool

                            const parse_fn: MappedParserFn(InnerType) = struct {
                                fn parse_fn(str: []const u8) ParserResult(InnerType) {
                                    const value: bool = bool_blk: {
                                        if (str.len == 0) {
                                            break :bool_blk true;
                                        }
                                        const bool_from_flag = parse_boolean(str);

                                        if (bool_from_flag == null) {
                                            return ParserResult(InnerType){ .err = "TODO: better error" };
                                        }

                                        break :bool_blk bool_from_flag;
                                    };
                                    return ParserResult(InnerType){ .ok = value };
                                }
                            }.parse_fn;

                            break :blk parse_fn;
                        },
                        .value => |val| {

                            //TODO: assert that O[name] is the correct type

                            const parse_fn: MappedParserFn(InnerType) = struct {
                                fn parse_fn(str: []const u8) ParserResult(InnerType) {
                                    const value: InnerType = value_blk: {
                                        if (str.len == 0) {
                                            return ParserResult(InnerType){ .err = "TODO: missing value, better error" };
                                        }

                                        const result: ParserResult(InnerType) = switch (val) {
                                            .number => |number_type| parse_number(number_type)(str),
                                            .custom => |custom_fn| custom_fn(str),
                                            .custom_advanced => |adv_fn| adv_fn(str),
                                        };

                                        break :value_blk switch (result) {
                                            .ok => |val1| val1,
                                            .err => |err| {
                                                return ParserResult(InnerType){ .err = err };
                                            },
                                        };
                                    };
                                    return ParserResult(InnerType){ .ok = value };
                                }
                            }.parse_fn;

                            break :blk parse_fn;
                        },
                    }
                };

                @field(descriptions_object, desc.name) = GenericDescription(InnerType){
                    .type = InnerType,
                    .description = desc.description,
                    .long = desc.long,
                    .name = desc.name,
                    .short = desc.short,
                    .parse_fn = parse_fn,
                };
            }

            return .{
                .descriptions = descriptions_object,
            };
        }

        pub fn deinit(self: *Self, allocator: std.mem.Allocator) void {
            allocator.free(self.descriptions);
        }

        pub fn printHelp(self: *const Self, program: []const u8) !void {
            var stdout_buffer: [tty.buffer_length]u8 = undefined;
            var stdout = tty.StdoutWriter.create(&stdout_buffer);

            try stdout.print("Usage: {s} [options]\n", .{program});

            const fields_info = @typeInfo(GenericDescriptions(O)).@"struct".fields;

            inline for (fields_info) |field_info| {
                const description = @field(self.descriptions, field_info.name);

                try stdout.print("\t--{s}=<{s}>, -{c}=<{s}>: {s}\n", .{ description.long, description.name, description.short, description.name, description.description });
            }

            try stdout.print("\t--help, -h, -?: print this help\n", .{});

            try stdout.flush();
        }

        pub fn parse(self: *const Self, alloc: std.mem.Allocator) !Options {
            const args = std.process.argsAlloc(alloc) catch
                @panic("unable to parse command line args");
            defer std.process.argsFree(alloc, args);

            var options: Options = Options.default();

            if (args.len == 0) {
                return options;
            }

            const program: []const u8 = args[0];

            const actualArgs = args[1..];

            var i: usize = 0;

            const fields_info = @typeInfo(GenericDescriptions(O)).@"struct".fields;

            while (i < actualArgs.len) {
                const arg = actualArgs[i];

                if (std.mem.eql(u8, arg, "--help") or std.mem.eql(u8, arg, "-h") or std.mem.eql(u8, arg, "-?")) {
                    try self.printHelp(program);
                    std.process.exit(0);
                }

                {
                    var advance: usize = 0;

                    find_loop: inline for (fields_info) |field_info| {
                        const description = @field(self.descriptions, field_info.name);

                        const shortStr = [_]u8{description.short};

                        const longEq1 = SliceWrapper(u8, 2).fromArray([_]([]const u8){ "--", description.long });
                        const shortEq1 = SliceWrapper(u8, 2).fromArray([_]([]const u8){ "-", &shortStr });

                        if (longEq1.eql(arg) or shortEq1.eql(arg)) {
                            advance = 1;

                            if (!description.isFlag()) {
                                if (i + 1 < actualArgs.len) {
                                    advance = 2;

                                    const toParse = actualArgs[i + 1];

                                    const parsed = description.parse(toParse);

                                    @field(options, description.name) = parsed;
                                    break :find_loop;
                                } else {
                                    std.debug.panic("to few argument for option {s} given", .{description.name});
                                    unreachable;
                                }
                            } else {
                                @field(options, description.name) = true;
                            }
                        }

                        const longEq2 = SliceWrapper(u8, 3).fromArray([_]([]const u8){ "--", description.long, "=" });
                        const shortEq2 = SliceWrapper.fromArray(u8, 3)([_]([]const u8){ "-", &shortStr, "=" });

                        if (longEq2.otherStartsWith(arg) or shortEq2.otherStartsWith(arg)) {
                            advance = 1;

                            const isShort = arg[shortEq2.len - 1] == '=';
                            const valueStr = if (isShort) arg[shortEq2.len..] else arg[longEq2.len..];

                            if (description.isFlag()) {
                                std.debug.panic("{s} is a flag option, specifying = is not valid", .{description.name});
                                unreachable;
                            }

                            const parsed = description.parse(valueStr);

                            description.setField(&options, parsed);
                            break :find_loop;
                        }
                    }

                    if (advance == 0) {
                        try self.printHelp(program);
                        std.debug.panic("unrecognized command line argument: {s}", .{arg});
                        unreachable;
                    }

                    i += advance;
                }
                // while loop ends here
            }
        }
    };
}
