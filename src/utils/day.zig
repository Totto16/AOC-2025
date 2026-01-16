const std = @import("std");
const tty = @import("tty");
const terminal_progress = @import("terminal_progress");

pub const Solution = union(enum) {
    u64: u64,
    string: []const u8,

    pub fn format(
        self: Solution,
        writer: anytype,
    ) !void {
        switch (self) {
            .u64 => |num| {
                try writer.print("number {d}", .{num});
            },
            .string => |str| {
                try writer.print("string {s}", .{str});
            },
        }
    }
};

pub const SolveErrors = error{ PredicateNotMet, ParseError, NotSolved, OutOfMemory, OtherError };

pub const SolveResult = SolveErrors!Solution;

const SolveFn = *const fn (allocator: std.mem.Allocator, input: []const u8) SolveResult;

const SolveExtendedFn = *const fn (allocator: std.mem.Allocator, input: []const u8, category: SolveCategory) SolveResult;

const SolveFnBoth = *const fn (allocator: std.mem.Allocator, input: []const u8, which: WhichPart, category: SolveCategory) SolveResult;

const IndividualSolver = struct {
    first: SolveFn,
    second: SolveFn,
};

const IndividualExtendedSolver = struct {
    first: SolveExtendedFn,
    second: SolveExtendedFn,
};

pub const Solver = union(enum) {
    both: SolveFnBoth,
    individual: IndividualSolver,
    individual_extended: IndividualExtendedSolver,
};

pub const Solutions = struct {
    solution: Solution,
    real_value: ?Solution = null,
};

pub const SolutionsWrapper = union(enum) { pending, implemented: Solutions };

pub const BothSolutions = struct { first: SolutionsWrapper, second: SolutionsWrapper };

pub const SingleCustomInput = struct {
    input: []const u8,
    example_input: []const u8,
};

pub const CustomInputs = struct {
    first: SingleCustomInput,
    second: SingleCustomInput,
};

pub const Inputs = union(enum) {
    default,
    both_same,
    custom: CustomInputs,
};

pub const WhichPart = enum(u1) {
    first = 0,
    second = 1,
};

pub const SolveCategory = enum(u1) {
    example = 0,
    normal = 1,
};

const FileType = enum(u1) {
    FileTypeNormal,
    FileTypeExample,
};

const day_fmt = "{}[Day {}{d}{}]{}";

fn getDayFmtArgs(day: u32, style_after: tty.Style) struct { tty.FormatColorSimple, tty.FormatColorSimple, u32, tty.FormatColorSimple, tty.Style } {
    const day_color: tty.FormatColorSimple = tty.FormatColorSimple.Yellow;

    return .{ day_color, tty.FormatColorSimple.Cyan, day, day_color, style_after };
}

const FileGetResult = union(enum) {
    found: []const u8,
    not_found: []const u8,
};

pub const DayOptions = struct {
    profile: bool,
    part: ?WhichPart,

    pub fn default() DayOptions {
        return .{
            .profile = false,
            .part = null,
        };
    }
};

pub fn tryParsePart(str: []const u8) WhichPart {
    const result = std.fmt.parseUnsigned(u32, str, 0) catch {
        std.debug.panic("unable to parse --part command line argument: {s}\n not a valid number\n", .{str});
    };

    switch (result) {
        1 => {
            return .first;
        },
        2 => {
            return .second;
        },
        else => {
            std.debug.panic("unable to parse --part command line argument: {s}\nnot a valid part number: {}", .{ str, result });
        },
    }
}

fn printDayHelp(program: []const u8) !void {
    var stdout_buffer: [tty.buffer_length]u8 = undefined;
    var stdout = tty.StdoutWriter.create(&stdout_buffer);

    try stdout.print("Usage: {s} [options]\n", .{program});
    try stdout.print("\t--part=<part>, -n=<part>: specify the part to run\n", .{});
    try stdout.print("\t--help, -h, -?: print this help\n", .{});
    try stdout.print("\t--profile, -p: profile times\n", .{});
}

fn parseDayOptions(alloc: std.mem.Allocator) !DayOptions {
    const args = std.process.argsAlloc(alloc) catch
        @panic("unable to parse command line args");
    defer std.process.argsFree(alloc, args);

    var options: DayOptions = DayOptions{
        .part = null,
        .profile = false,
    };

    for (args[1..]) |arg| {
        if (std.mem.startsWith(u8, arg, "--part=") or std.mem.startsWith(u8, arg, "-n=")) {
            const part_str = if (arg["-n=".len - 1] == '=') arg["-n=".len..] else arg["--part=".len..];
            options.part = tryParsePart(part_str);
        } else if (std.mem.eql(u8, arg, "--help") or std.mem.eql(u8, arg, "-h") or std.mem.eql(u8, arg, "-?")) {
            try printDayHelp(args[0]);
            std.process.exit(0);
        } else if (std.mem.eql(u8, arg, "--profile") or std.mem.eql(u8, arg, "-p")) {
            options.profile = true;
        } else {
            try printDayHelp(args[0]);
            std.debug.panic("unrecognized command line argument: {s}", .{arg});
        }
    }

    return options;
}

const TestDayOptions = struct { part: ?WhichPart };

fn printTestHelp(program: []const u8) !void {
    var stdout_buffer: [tty.buffer_length]u8 = undefined;
    var stdout = tty.StdoutWriter.create(&stdout_buffer);

    try stdout.print("Usage: {s} [options]\n", .{program});
    try stdout.print("\t--part=<part>, -n=<part>: specify the part to run\n", .{});
    try stdout.print("\t--help, -h, -?: print this help\n", .{});
}

fn parseTestOptions(alloc: std.mem.Allocator) !TestDayOptions {
    const args = std.process.argsAlloc(alloc) catch
        @panic("unable to parse command line args");
    defer std.process.argsFree(alloc, args);

    var options: TestDayOptions = TestDayOptions{
        .part = null,
        .profile = false,
    };

    for (args[1..]) |arg| {
        if (std.mem.startsWith(u8, arg, "--part=") or std.mem.startsWith(u8, arg, "-n=")) {
            const part_str = if (arg["-n=".len - 1] == '=') arg["-n=".len..] else arg["--part=".len..];
            options.part = tryParsePart(part_str);
        } else if (std.mem.eql(u8, arg, "--help") or std.mem.eql(u8, arg, "-h") or std.mem.eql(u8, arg, "-?")) {
            try printTestHelp(args[0]);
            std.process.exit(0);
        } else if (std.mem.eql(u8, arg, "--profile") or std.mem.eql(u8, arg, "-p")) {
            options.profile = true;
        } else {
            try printTestHelp(args[0]);
            std.debug.panic("unrecognized command line argument: {s}", .{arg});
        }
    }

    return options;
}

pub const Day = struct {
    solver: Solver,
    solutions: BothSolutions,
    inputs: Inputs,
    root: []const u8,
    num: u32,

    fn solve(self: *const Day, allocator: std.mem.Allocator, input: []const u8, which: WhichPart, category: SolveCategory) !Solution {
        switch (self.solver) {
            .both => |func| return func(allocator, input, which, category),
            .individual => |individual| {
                switch (which) {
                    .first => return individual.first(allocator, input),
                    .second => return individual.second(allocator, input),
                }
            },
            .individual_extended => |individual_ex| {
                switch (which) {
                    .first => return individual_ex.first(allocator, input, category),
                    .second => return individual_ex.second(allocator, input, category),
                }
            },
        }
    }

    fn getSolutions(example: SolutionsWrapper) ?Solutions {
        switch (example) {
            .pending => return null,
            .implemented => |sol| {
                return sol;
            },
        }
    }

    fn readFileAbs(allocator: std.mem.Allocator, path: []const u8) ![]u8 {
        var opened_file = try std.fs.openFileAbsolute(path, .{ .mode = .read_only });
        defer opened_file.close();

        var buf: [4096]u8 = undefined;

        var file_reader = opened_file.reader(&buf);
        const reader = &file_reader.interface;

        return try reader.allocRemaining(allocator, .unlimited);
    }

    fn getFileName(self: *const Day, allocator: std.mem.Allocator, file_type: FileType, which: WhichPart) ![]const u8 {
        const file_name = blk: {
            switch (self.inputs) {
                .default => {
                    switch (file_type) {
                        .FileTypeNormal => {
                            const file_name: []const u8 = if (which == .first) "input_01.txt" else "input_02.txt";
                            break :blk file_name;
                        },
                        .FileTypeExample => {
                            const file_name: []const u8 = if (which == .first) "example_01.txt" else "example_02.txt";
                            break :blk file_name;
                        },
                    }
                },
                .both_same => {
                    switch (file_type) {
                        .FileTypeNormal => {
                            break :blk "input.txt";
                        },
                        .FileTypeExample => {
                            break :blk "example.txt";
                        },
                    }
                },
                .custom => |custom_inp| {
                    switch (file_type) {
                        .FileTypeNormal => {
                            const file_name: []const u8 = if (which == .first) custom_inp.first.input else custom_inp.second.input;
                            break :blk file_name;
                        },
                        .FileTypeExample => {
                            const file_name: []const u8 = if (which == .first) custom_inp.first.example_input else custom_inp.second.example_input;
                            break :blk file_name;
                        },
                    }
                },
            }
        };

        const file = if (std.fs.path.isAbsolute(file_name)) try allocator.dupe(u8, file_name) else try std.fs.path.join(allocator, &[_][]const u8{ self.root, file_name });

        std.debug.assert(std.fs.path.isAbsolute(file));

        return file;
    }

    fn getFile(self: *const Day, allocator: std.mem.Allocator, file_type: FileType, which: WhichPart) !FileGetResult {
        const file_name = try self.getFileName(allocator, file_type, which);
        errdefer allocator.free(file_name);

        const file = if (std.fs.path.isAbsolute(file_name)) try allocator.dupe(u8, file_name) else try std.fs.path.join(allocator, &[_][]const u8{ self.root, file_name });
        defer allocator.free(file);

        std.debug.assert(std.fs.path.isAbsolute(file));

        const result = readFileAbs(allocator, file) catch |err| blk: {
            if (err != error.FileNotFound) {
                return err;
            }
            break :blk null;
        };

        if (result) |r| {
            allocator.free(file_name);

            return FileGetResult{ .found = r };
        } else {
            return FileGetResult{ .not_found = file_name };
        }
    }

    fn getNormalFile(self: *const Day, allocator: std.mem.Allocator, which: WhichPart) !FileGetResult {
        return self.getFile(allocator, .FileTypeNormal, which);
    }

    fn getExampleFile(self: *const Day, allocator: std.mem.Allocator, which: WhichPart) !FileGetResult {
        return self.getFile(allocator, .FileTypeExample, which);
    }

    fn printErrorStr(which: WhichPart, is_normal: bool, num: u32, comptime fmt: []const u8, args: anytype) !void {
        const part = if (which == .first) "1" else "2";
        const type_ = if (is_normal) "Part" else "Example";

        try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " {s} {s}: {}" ++ fmt ++ "\n", getDayFmtArgs(num, tty.Style{ .foreground = .Red }) ++ .{ type_, part, tty.Style{ .foreground = .Red, .font_style = .{ .bold = true } } } ++ args);
    }

    fn printErrorImpl(which: WhichPart, is_normal: bool, err: SolveErrors, num: u32) !void {
        switch (err) {
            error.PredicateNotMet => {
                try Day.printErrorStr(which, is_normal, num, "predicate not met", .{});
                return;
            },
            error.ParseError => {
                try Day.printErrorStr(which, is_normal, num, "parse error", .{});
                return err;
            },
            error.NotSolved => {
                try Day.printErrorStr(which, is_normal, num, "not solved", .{});
                return;
            },
            error.OutOfMemory => {
                try Day.printErrorStr(which, is_normal, num, "OutOfMemory", .{});
                return;
            },
            error.OtherError => {
                try Day.printErrorStr(which, is_normal, num, "other error", .{});
                return;
            },
        }

        unreachable;
    }

    fn printError(self: *const Day, which: WhichPart, is_normal: bool, err: SolveErrors) !void {
        return Day.printErrorImpl(which, is_normal, err, self.num);
    }

    fn printResult(self: *const Day, which: WhichPart, solution: Solution) !void {
        const part = if (which == .first) "1" else "2";

        try tty.StdoutWriter.global().printWithDefaultColor(day_fmt ++ " Solution for part {}{s}{} is: {}{f}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Green }) ++ .{ tty.Style{ .foreground = .Cyan, .font_style = .{ .bold = true } }, part, tty.Style{ .foreground = .Green }, tty.Style{ .foreground = .Magenta, .font_style = .{ .bold = true } }, solution });
    }

    pub fn runMain(self: *const Day) !void {
        var gpa = std.heap.GeneralPurposeAllocator(.{}){};
        defer _ = gpa.deinit();

        const options = try parseDayOptions(gpa.allocator());

        try self.runAdvanced(gpa.allocator(), options, null);
    }

    pub fn run(self: *const Day, allocator: std.mem.Allocator) !void {
        return self.runAdvanced(allocator, null, null);
    }

    pub fn runAdvanced(self: *const Day, allocator: std.mem.Allocator, options: ?DayOptions, progress_sub_manager: ?*terminal_progress.ProgressSubManager) !void {
        if (progress_sub_manager) |p| {
            try self.runImpl(allocator, options, p);
            return;
        }

        var stdout_buffer: [terminal_progress.buffer_length]u8 = undefined;

        var progress_manager = terminal_progress.ProgressManager.init(&stdout_buffer, 1);

        try progress_manager.start();

        var sub_manager = progress_manager.sub_manager();

        try self.runImpl(allocator, options, &sub_manager);

        try sub_manager.end();
        try progress_manager.end();
    }

    fn runImpl(self: *const Day, allocator: std.mem.Allocator, options_opt: ?DayOptions, progress_sub_manager: *terminal_progress.ProgressSubManager) !void {
        const options: DayOptions = blk: {
            if (options_opt) |options| {
                break :blk options;
            } else {
                break :blk DayOptions.default();
            }
        };

        var tracker: Tracker = Tracker.init();

        //TODO. collect the two things in advance, so that the progress manager knows, the amount of progress in advance
        var sub_node: terminal_progress.ProgressNode = progress_sub_manager.start(0);

        {
            const file_1 = try self.getNormalFile(allocator, .first);

            switch (file_1) {
                .found => |input_1| {
                    defer allocator.free(input_1);

                    tracker.startTiming();
                    try sub_node.addItems(1);

                    if (options.part != WhichPart.second) {
                        const solution_1 = self.solve(allocator, input_1, .first, .normal) catch |err| {
                            try self.printError(.first, true, err);
                            return;
                        };

                        const tracker_result = tracker.endTiming();
                        if (options.profile) {
                            try tracker_result.display();
                        }
                        try sub_node.completeOne();
                        try self.printResult(.first, solution_1);
                    } else {
                        // skip this one
                        try sub_node.completeOne();
                    }
                },
                .not_found => |file_name| {
                    defer allocator.free(file_name);
                    try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for part 1 not found: {s}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }) ++ .{file_name});
                },
            }
        }

        {
            const file_2 = try self.getNormalFile(allocator, .second);

            switch (file_2) {
                .found => |input_2| {
                    defer allocator.free(input_2);

                    tracker.startTiming();
                    try sub_node.addItems(1);

                    if (options.part != WhichPart.first) {
                        const solution_2 = self.solve(allocator, input_2, .second, .normal) catch |err| {
                            try self.printError(.second, true, err);
                            return;
                        };

                        const tracker_result = tracker.endTiming();
                        if (options.profile) {
                            try tracker_result.display();
                        }
                        try sub_node.completeOne();

                        try self.printResult(.second, solution_2);
                    } else {
                        // skip this one
                        try sub_node.completeOne();
                    }
                },
                .not_found => |file_name| {
                    defer allocator.free(file_name);
                    try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for part 2 not found: {s}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }) ++ .{file_name});
                },
            }
        }

        try progress_sub_manager.end();
    }

    pub fn testExample(allocator: std.mem.Allocator, solveFn: SolveFn, solution: Solution, root: []const u8, file_name: []const u8) !void {
        const file = if (std.fs.path.isAbsolute(file_name)) try allocator.dupe(u8, file_name) else try std.fs.path.join(allocator, &[_][]const u8{ root, file_name });
        defer allocator.free(file);

        std.debug.assert(std.fs.path.isAbsolute(file));

        const result = readFileAbs(allocator, file) catch |err| blk: {
            if (err != error.FileNotFound) {
                return err;
            }
            break :blk null;
        };

        if (result) |input| {
            defer allocator.free(input);

            const solution_1 = solveFn(allocator, input) catch |err| {
                try Day.printErrorImpl(.first, false, err, 0);
                try std.testing.expect(false);
                return;
            };

            try std.testing.expectEqual(solution, solution_1);
        } else {
            defer allocator.free(file_name);
            try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for example 1 not found: {s}\n", getDayFmtArgs(0, tty.Style{ .foreground = .Red }) ++ .{file_name});
        }
    }

    pub fn testMain(self: *const Day) !void {
        var gpa = std.heap.GeneralPurposeAllocator(.{}){};
        defer _ = gpa.deinit();

        const testOptions = try parseTestOptions(gpa.allocator());

        try self.@"test"(gpa.allocator(), testOptions.part);
    }

    pub fn @"test"(self: *const Day, allocator: std.mem.Allocator, part: ?WhichPart) !void {
        {
            const solutions_1m = Day.getSolutions(self.solutions.first);

            if (solutions_1m) |solutions_1| {
                const file_1 = try self.getExampleFile(allocator, .first);
                switch (file_1) {
                    .found => |input_1| {
                        defer allocator.free(input_1);

                        if (part != WhichPart.second) {
                            const solution_1 = self.solve(allocator, input_1, .first, .example) catch |err| {
                                try self.printError(.first, false, err);
                                try std.testing.expect(false);
                                return;
                            };

                            try std.testing.expectEqual(solutions_1.solution, solution_1);
                        } else {
                            //skip this part
                        }
                    },
                    .not_found => |file_name| {
                        defer allocator.free(file_name);
                        try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for example 1 not found: {s}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }) ++ .{file_name});
                    },
                }
            } else {
                if (part == WhichPart.first) {
                    try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " Solution function part 1 not found, but requested it explicitly\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }));
                }
            }
        }

        {
            const solutions_2m = Day.getSolutions(self.solutions.second);

            if (solutions_2m) |solutions_2| {
                const file_2 = try self.getExampleFile(allocator, .second);
                switch (file_2) {
                    .found => |input_2| {
                        defer allocator.free(input_2);

                        if (part != WhichPart.first) {
                            const solution_2 = self.solve(allocator, input_2, .second, .example) catch |err| {
                                try self.printError(.second, false, err);
                                try std.testing.expect(false);
                                return;
                            };

                            try std.testing.expectEqual(solutions_2.solution, solution_2);
                        } else {
                            //skip this part
                        }
                    },
                    .not_found => |file_name| {
                        defer allocator.free(file_name);
                        try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for example 2 not found: {s}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }) ++ .{file_name});
                    },
                }
            } else {
                if (part == WhichPart.second) {
                    try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " Solution function part 2 not found, but requested it explicitly\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }));
                }
            }
        }

        // "real" solutions, to test everything again!

        {
            const solutions_1m = Day.getSolutions(self.solutions.first);

            if (solutions_1m) |solutions_1| {
                if (solutions_1.real_value) |real_sol| {
                    const file_1 = try self.getNormalFile(allocator, .first);
                    switch (file_1) {
                        .found => |input_1| {
                            defer allocator.free(input_1);

                            if (part != WhichPart.second) {
                                const solution_1 = self.solve(allocator, input_1, .first, .normal) catch |err| {
                                    try self.printError(.first, false, err);
                                    try std.testing.expect(false);
                                    return;
                                };

                                try std.testing.expectEqual(real_sol, solution_1);
                            } else {
                                //skip this part
                            }
                        },
                        .not_found => |file_name| {
                            defer allocator.free(file_name);
                            try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for part 1 not found: {s}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }) ++ .{file_name});
                        },
                    }
                }
            } else {
                if (part == WhichPart.first) {
                    try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " Solution function part 1 not found, but requested it explicitly\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }));
                }
            }
        }

        {
            const solutions_2m = Day.getSolutions(self.solutions.second);

            if (solutions_2m) |solutions_2| {
                if (solutions_2.real_value) |real_sol| {
                    const file_2 = try self.getNormalFile(allocator, .second);
                    switch (file_2) {
                        .found => |input_2| {
                            defer allocator.free(input_2);

                            if (part != WhichPart.first) {
                                const solution_2 = self.solve(allocator, input_2, .second, .normal) catch |err| {
                                    try self.printError(.second, false, err);
                                    try std.testing.expect(false);
                                    return;
                                };

                                try std.testing.expectEqual(real_sol, solution_2);
                            } else {
                                //skip this part
                            }
                        },
                        .not_found => |file_name| {
                            defer allocator.free(file_name);
                            try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " File for part 2 not found: {s}\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }) ++ .{file_name});
                        },
                    }
                }
            } else {
                if (part == WhichPart.second) {
                    try tty.StderrWriter.global().printWithDefaultColor(day_fmt ++ " Solution function part 2 not found, but requested it explicitly\n", getDayFmtArgs(self.num, tty.Style{ .foreground = .Red }));
                }
            }
        }
    }
};

//from: https://gist.github.com/karlseguin/c6bea5b35e4e8d26af6f81c22cb5d76b/1f317ebc9cd09bc50fd5591d09c34255e15d1d85
// modified heavily
const Tracker = struct {
    timer: std.time.Timer,

    fn init() Tracker {
        const timer = std.time.Timer.start() catch @panic("failed to start timer");

        return .{
            .timer = timer,
        };
    }

    const TestInfo = struct {
        ns: u64,
        fn display(self: *const TestInfo) !void {
            const ms = @as(f64, @floatFromInt(self.ns)) / 1_000_000.0;
            try tty.StdoutWriter.global().printWithDefaultColor("Took: {}{d:.2}{} ms\n", .{
                tty.Style{ .foreground = .Cyan, .font_style = .{ .bold = true } },
                ms,
                tty.Style{ .foreground = .Blue },
            });
        }
    };

    fn startTiming(self: *Tracker) void {
        self.timer.reset();
    }

    fn endTiming(self: *Tracker) TestInfo {
        var timer = self.timer;
        const ns = timer.lap();
        return TestInfo{ .ns = ns };
    }

    fn compareTiming(context: void, a: TestInfo, b: TestInfo) std.math.Order {
        _ = context;
        return std.math.order(a.ns, b.ns);
    }
};
