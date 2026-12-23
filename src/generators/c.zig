const std = @import("std");
const Dir = std.Io.Dir;
const FnMeta = std.builtin.Type.Fn;
const StructMeta = std.builtin.Type.Struct;
const EnumMeta = std.builtin.Type.Enum;
const UnionMeta = std.builtin.Type.Union;

const Language = enum {
    C,
    Cpp,
};

pub fn C_Generator(comptime lang: Language) type {
    return struct {
        out: std.Io.Writer.Allocating,
        file: std.Io.File,
        io: std.Io,
        currently_inside_args: bool,
        names: std.StringArrayHashMapUnmanaged([]const []const u8) = .empty,

        const Self = @This();

        pub fn init(comptime src_file: []const u8, dst_dir: *Dir, io: std.Io) Self {
            const file = dst_dir.createFile(io, comptime filebase(src_file) ++ if (lang == .C) ".h" else ".hpp", .{}) catch
                @panic("Failed to create header file for source: " ++ src_file);

            var res = Self{ .file = file, .io = io, .out = .init(std.heap.page_allocator), .currently_inside_args = false };

            // write the header's header, lol
            res.write("#ifndef _" ++ comptime filebase(src_file) ++ "_H\n\n#define _" ++ filebase(src_file) ++ "_H\n");
            if (lang == .C) {
                res.write("#include <stddef.h>\n#include <stdint.h>\n#include <stdbool.h>\n\n");
            } else {
                res.write("#include <cstddef>\n#include <cstdint>\n#include <cstdbool>\n\n");
            }

            return res;
        }

        fn filebase(src_file: []const u8) []const u8 {
            const filebaseext = std.fs.path.basename(src_file);
            return filebaseext[0 .. filebaseext.len - 4];
        }

        pub fn deinit(self: *Self) void {
            self.write("\n#endif\n");
            self.file.writeStreamingAll(self.io, self.out.written()) catch unreachable;
            self.file.close(self.io);
            self.out.deinit();
        }

        pub fn gen_opaque(self: *Self, comptime name: []const u8) void {
            self.write("typedef struct ");
            self.write(name);
            self.write("* ");
            self.write(name);
            self.write("_t;\n");
        }

        pub fn gen_func(self: *Self, comptime name: []const u8, comptime meta: FnMeta, pointer: bool, names: ?[]const []const u8) void {
            switch (meta.attrs.@"callconv") {
                .naked => self.write("__attribute__((naked)) "),
                .x86_stdcall => self.write("__attribute__((stdcall)) "),
                .x86_fastcall => self.write("__attribute__((fastcall)) "),
                .x86_thiscall => self.write("__attribute__((thiscall)) "),
                else => {},
            }
            if (!pointer) {
                self.write("extern ");
                if (lang == .Cpp) {
                    self.write("\"C\" ");
                }
                self.writeType(meta.return_type.?, null);
                self.write(" ");
            }
            self.write(name ++ "(");

            self.currently_inside_args = true;
            inline for (meta.param_types, 0..) |maybe_arg, i| {
                const arg = maybe_arg orelse continue;
                self.writeType(arg, null);
                if (names) |n| {
                    self.write(" ");
                    self.write(n[i]);
                } else {
                    self.out.writer.print(" arg{}", .{i}) catch unreachable;
                }
                if (i != meta.param_types.len - 1)
                    self.write(", ");
            }
            self.currently_inside_args = false;

            self.write(")");
            if (!pointer) {
                self.write(";\n\n");
            }
        }

        pub fn gen_struct(self: *Self, comptime name: []const u8, comptime meta: StructMeta) void {
            self.write("typedef struct ");

            if (meta.layout == .@"packed")
                self.write("__attribute__((__packed__)) ");

            self.write(name ++ " {\n");

            inline for (meta.field_names, meta.field_types) |field_name, field_type| {
                self.write("   ");

                const info = @typeInfo(field_type);
                if (info == .@"fn") {
                    continue; //skip struct functions
                }
                comptime var inner = info;
                inline while (inner == .optional or inner == .pointer) {
                    if (inner == .optional) {
                        inner = @typeInfo(inner.optional.child);
                    } else {
                        inner = @typeInfo(inner.pointer.child);
                    }
                }
                if (inner == .@"fn") {
                    self.writeType(inner.@"fn".return_type.?, null);
                    self.write(" (*" ++ field_name ++ ")");
                    self.writeType(field_type, self.names.get(name ++ "." ++ field_name)); //writes just arguments
                } else {
                    if (info == .array) {
                        self.writeType(info.array.child, null);
                    } else {
                        self.writeType(field_type, null);
                    }

                    self.write(" " ++ field_name);
                }

                if (info == .array) {
                    self.out.writer.print("[{}]", .{info.array.len}) catch unreachable;
                }

                self.write(";\n");
            }
            self.write("} " ++ name ++ "_t;\n\n");
        }

        pub fn gen_enum(self: *Self, comptime name: []const u8, comptime meta: EnumMeta) void {
            self.write("enum " ++ name ++ " {\n");

            comptime var last = 0;
            inline for (meta.field_names, meta.field_values, 0..) |field_name, field_value, i| {
                self.write("    " ++ field_name);

                // if field value is unexpected/custom, manually define it
                if ((i == 0 and field_value != 0) or (i > 0 and field_value > last + 1)) {
                    self.out.writer.print(" = {}", .{field_value}) catch unreachable;
                }

                self.write(",\n");

                last = field_value;
            }

            self.write("};\n\n");
        }

        pub fn gen_union(self: *Self, comptime name: []const u8, comptime meta: UnionMeta) void {
            self.write("typedef union ");

            self.write(name ++ " {\n");

            inline for (meta.field_names, meta.field_types) |field_name, field_type| {
                self.write("   ");
                self.writeType(field_type, null);
                self.write(" " ++ field_name ++ ";\n");
            }
            self.write("} " ++ name ++ "_t;\n\n");
        }

        fn writeType(self: *Self, comptime T: type, argument_names: ?[]const []const u8) void {
            switch (T) {
                anyopaque => self.write("void"),
                void => self.write("void"),
                bool => self.write("bool"),
                usize => self.write("size_t"),
                isize => self.write("int"),
                u8 => self.write("uint8_t"),
                u16 => self.write("uint16_t"),
                u32 => self.write("uint32_t"),
                u64 => self.write("uint64_t"),
                i8 => self.write("int8_t"),
                i16 => self.write("int16_t"),
                i24 => self.write("int24_t"),
                i32 => self.write("int32_t"),
                i64 => self.write("int64_t"),
                [*]bool => self.write("bool*"),
                [*]usize => self.write("size_t*"),
                [*]isize => self.write("int*"),
                [*]u8 => self.write("uint8_t*"),
                [*]u16 => self.write("uint16_t*"),
                [*]u32 => self.write("uint32_t*"),
                [*]u64 => self.write("uint64_t*"),
                [*]i8 => self.write("int8_t*"),
                [*]i16 => self.write("int16_t*"),
                [*]i32 => self.write("int32_t*"),
                [*]i64 => self.write("int64_t*"),
                else => {
                    const meta = @typeInfo(T);
                    switch (meta) {
                        .pointer => {
                            const child = meta.pointer.child;
                            const childmeta = @typeInfo(child);
                            if (childmeta == .@"struct" and childmeta.@"struct".layout != .@"extern") {
                                self.write("void");
                                self.write("*");
                            } else {
                                if (childmeta == .@"fn") {
                                    self.writeType(child, argument_names);
                                } else {
                                    self.writeType(child, argument_names);
                                    if (childmeta != .@"opaque" or child == anyopaque)
                                        self.write("*");
                                }
                            }
                        },
                        .optional => self.writeType(meta.optional.child, argument_names),
                        .array => @compileError("Handle goofy looking C Arrays in the calling function"),
                        .@"fn" => gen_func(self, "", meta.@"fn", true, argument_names),
                        else => {
                            const fully_qualified = @typeName(T);
                            var iterator = std.mem.splitBackwardsScalar(u8, fully_qualified, '.');
                            const name = iterator.next().?;
                            switch (meta) {
                                .@"struct" => {
                                    if (self.currently_inside_args) {
                                        self.write("struct ");
                                        self.write(name);
                                    } else {
                                        self.write(name);
                                        self.write("_t");
                                    }
                                },
                                .@"opaque" => {
                                    self.write(name);
                                    self.write("_t");
                                },
                                else => {
                                    self.write(name);
                                },
                            }
                        },
                    }
                },
            }
        }

        fn write(self: *Self, str: []const u8) void {
            self.out.writer.writeAll(str) catch unreachable;
        }
    };
}
