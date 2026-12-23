const std = @import("std");
const builtin = std.builtin;

// Provided generators
pub const C_Generator = @import("generators/c.zig").C_Generator;
pub const Python_Generator = @import("generators/python.zig").Python_Generator;
pub const Ordered_Generator = @import("generators/ordered.zig").Ordered_Generator;

const GeneratorInterface = struct {
    fn init() void {}
    fn deinit() void {}
    fn gen_opaque() void {}
    fn gen_func() void {}
    fn gen_struct() void {}
    fn gen_enum() void {}
    fn gen_union() void {}
};

fn validateGenerator(comptime Generator: type) void {
    comptime {
        const interface = @typeInfo(GeneratorInterface).@"struct".decl_names;

        for (interface) |decl| {
            if (@hasDecl(Generator, decl) == false) {
                @compileError("Generator: '" ++
                    @typeName(Generator) ++
                    "' is missing function: " ++
                    decl);
            }
        }
    }
}

pub fn HeaderGen(comptime S: type, comptime libname: []const u8, comptime libdir: []const u8) type {
    const all_decls: []const [:0]const u8 = @typeInfo(S).@"struct".decl_names;
    const source_file: []const u8 = libname ++ ".zig";

    return struct {
        /// Maps function names to their argument names
        names: std.StringArrayHashMapUnmanaged([]const []const u8) = .empty,

        const Self = @This();

        pub fn init() Self {
            return Self{};
        }

        pub fn exec(self: Self, io: std.Io, comptime Generator: type) void {
            validateGenerator(Generator);

            const cwd = std.Io.Dir.cwd();
            cwd.createDir(io, libdir, .default_dir) catch |e| switch (e) {
                error.PathAlreadyExists => {},
                else => @panic("Failed to init headers folder"),
            };

            var hdr_dir = cwd.openDir(io, libdir, .{}) catch @panic("Failed to open header dir");
            defer hdr_dir.close(io);

            var gen = Generator.init(source_file, &hdr_dir, io);
            if (@hasField(Generator, "names")) {
                gen.names = self.names;
            }
            defer gen.deinit();

            inline for (all_decls) |decl| {
                const T = @TypeOf(@field(S, decl));
                comptime var info = @typeInfo(T);
                if (info == .type) {
                    info = @typeInfo(@field(S, decl));
                }
                // iterate exported fns
                switch (info) {
                    .@"fn" => {
                        const func = info.@"fn";
                        gen.gen_func(decl, func, false, self.names.get(@typeName(S) ++ "." ++ decl) orelse self.names.get(decl));
                        // iterate exported structs
                    },
                    .@"struct" => {
                        const layout = info.@"struct".layout;
                        if (layout == .@"extern" or layout == .@"packed") {
                            gen.gen_struct(decl, info.@"struct");
                        }
                    },
                    .@"union" => {
                        const layout = info.@"union".layout;
                        if (layout == .@"extern") {
                            gen.gen_union(decl, info.@"union");
                        }
                        // iterate exported enums
                        // do this first in case target lang needs enums defined before use
                    },
                    .@"enum" => {
                        gen.gen_enum(decl, info.@"enum");
                    },
                    .@"opaque" => {
                        gen.gen_opaque(decl);
                    },
                    else => {},
                }
            }
        }
    };
}
