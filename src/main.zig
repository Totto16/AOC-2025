const std = @import("std");
const utils = @import("utils");
const tty = @import("tty");
const parser = @import("parser");
const terminal_progress = @import("terminal_progress");

pub fn dayParser(str: []const u8) parser.ParserResult(u32) {
    const result = std.fmt.parseUnsigned(u32, str, 0) catch {
        return parser.ParserResult(u32){ .err = "not a valid number" };
    };

    if (result > 25) {
        return parser.ParserResult(u32){ .err = "not a valid day number" };
    }

    return parser.ParserResult(u32){ .ok = result };
}

const Options = struct {
    day: ?u32,
    part: ?utils.WhichPart,
    profile: bool,

    pub fn default() Options {
        return .{
            .day = null,
            .part = null,
            .profile = false,
        };
    }

    pub fn parse(args: std.process.Args, io: std.Io, allocator: std.mem.Allocator) !Options {
        const pars = parser.Parser(
            Options,
        ).init(.{
            parser.Description(utils.WhichPart){
                .name = "part",
                //
                .long = "part",
                .short = 'n',
                //
                .description = "specify the part to run",
                //
                .kind = .{
                    .value = .{
                        .custom_advanced = utils.day.partParser,
                    },
                },
            },

            parser.FlagDescription{
                .name = "profile",
                //
                .long = "profile",
                .short = 'p',
                .description = "profile the time",
                .kind = .flag,
            },

            parser.Description(u32){
                .name = "day",
                //
                .long = "day",
                .short = 'd',
                //
                .description = "specify the day to run",
                //
                .kind = .{
                    .value = .{
                        .custom_advanced = dayParser,
                    },
                },
            },
        });

        return pars.parse(args, io, allocator);
    }
};

fn runDay(day: utils.Day, io: std.Io, alloc: utils.Allocator, profile: bool, part: ?utils.WhichPart) !void {
    var stdout_buffer: [terminal_progress.buffer_length]u8 = undefined;

    var progress_manager = terminal_progress.ProgressManager.init(io, &stdout_buffer, 1);

    try progress_manager.start();

    var sub_manager = progress_manager.sub_manager();

    try day.runAdvanced(io, alloc, utils.DayOptions{
        .profile = profile,
        .part = part,
    }, &sub_manager);

    try sub_manager.end();
    try progress_manager.end();
}

fn runAllDays(days: std.array_list.AlignedManaged(utils.Day, null), io: std.Io, alloc: utils.Allocator, profile: bool, part: ?utils.WhichPart) !void {
    var stdout_buffer: [terminal_progress.buffer_length]u8 = undefined;

    var progress_manager = terminal_progress.ProgressManager.init(io, &stdout_buffer, @intCast(days.items.len));

    try progress_manager.start();
    for (days.items) |day| {
        var sub_manager = progress_manager.sub_manager();
        defer sub_manager.end() catch @panic("End failed!");

        try day.runAdvanced(io, alloc, utils.DayOptions{
            .profile = profile,
            .part = part,
        }, &sub_manager);
    }
    try progress_manager.end();
}

const main_helper = @import("main_helper");

pub fn main(init: std.process.Init) !void {
    const alloc = init.gpa;
    const io = init.io;

    const options = try Options.parse(init.minimal.args, io, alloc);

    const days: std.array_list.AlignedManaged(utils.Day, null) = try main_helper.getDays(alloc);
    defer days.deinit();

    if (options.day) |got_day| {
        if (got_day == 0) {
            try runAllDays(days, io, alloc, options.profile, options.part);
            return;
        }

        for (days.items) |day| {
            if (day.num == got_day) {
                try runDay(day, io, alloc, options.profile, options.part);
                return;
            }
        }

        std.debug.panic("invalid day: {}", .{got_day});
        return error.NoSuchDay;
    } else {
        try runAllDays(days, io, alloc, options.profile, options.part);
        return;
    }
}
