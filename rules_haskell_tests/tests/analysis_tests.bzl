load("@bazel_skylib//lib:sets.bzl", "sets")
load("@bazel_skylib//lib:unittest.bzl", "analysistest", "asserts")
load("@rules_cc//cc:defs.bzl", "CcInfo")

def _dynamic_libraries_in_runfiles_test_impl(ctx):
    env = analysistest.begin(ctx)

    target_under_test = analysistest.target_under_test(env)
    runfiles = sets.make(target_under_test[DefaultInfo].default_runfiles.files.to_list())

    dynamic_libs = [
        lib_to_link.dynamic_library
        for target in ctx.attr.libs
        for input in target[CcInfo].linking_context.linker_inputs.to_list()
        for lib_to_link in input.libraries
        if lib_to_link.dynamic_library != None
    ]
    for lib in dynamic_libs:
        asserts.true(
            env,
            sets.contains(runfiles, lib),
            "Expected library {} to be contained in the runfiles, but it was missing.".format(lib.short_path),
        )

    return analysistest.end(env)

dynamic_libraries_in_runfiles_test = analysistest.make(
    _dynamic_libraries_in_runfiles_test_impl,
    attrs = {
        "libs": attr.label_list(
            doc = "Check for these dynamic libraries among the runfiles.",
            providers = [CcInfo],
        ),
    },
)

def _compile_library_directories_test_impl(ctx):
    env = analysistest.begin(ctx)

    args = []
    for action in analysistest.target_actions(env):
        output = action.outputs.to_list()[0].basename
        if output.startswith("extra_args_") and output.endswith(("_HaskellBuildBinary", "_HaskellBuildBinaryProf")):
            args.extend(action.content.split("\n"))

    asserts.equals(
        env,
        ["-optl-L/library/directory", "-optl-L", "-optl/other/directory"],
        [arg for arg in args if arg in ["-optl" + flag for flag in ctx.attr.linker_flags]],
    )

    return analysistest.end(env)

compile_library_directories_test = analysistest.make(
    _compile_library_directories_test_impl,
    attrs = {
        "linker_flags": attr.string_list(
            doc = "The linker flags of the cc toolchain.",
        ),
    },
    config_settings = {
        "//command_line_option:extra_toolchains": "//tests/template-haskell-with-cbits:linker-flags-toolchain",
    },
)
