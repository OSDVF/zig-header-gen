const std = @import("std");

// This build.zig is only used as an example of using header_gen

pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});

    const mode = b.standardOptimizeOption(.{});

    // HEADER GEN BUILD STEP
    const exe = b.addExecutable(.{
        .name = "example",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/example/exports.zig"),
            .target = target,
            .optimize = mode,
        }),
    });
    exe.use_llvm = true;
    const header_gen_module = b.addModule("header_gen", .{
        .root_source_file = b.path("src/header_gen.zig"),
    });
    exe.root_module.addImport("header_gen", header_gen_module);
    b.installArtifact(exe);

    const run_cmd = b.addRunArtifact(exe);
    run_cmd.step.dependOn(b.getInstallStep());

    const run_step = b.step("headergen", "Run the app");
    run_step.dependOn(&run_cmd.step);
}
