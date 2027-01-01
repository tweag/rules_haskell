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

def _cxx_compiler_test_impl(ctx):
    env = analysistest.begin(ctx)

    flags_files = [
        action
        for action in analysistest.target_actions(env)
        if any([output.basename.startswith("compile_flags_") for output in action.outputs.to_list()])
    ]
    asserts.true(env, flags_files, "Expected actions that write the programs of GHC.")
    for action in flags_files:
        flags = action.content.splitlines()
        programs = {flag: program for flag, program in zip(flags, flags[1:])}
        asserts.equals(env, programs["-pgmc"], programs.get("-pgmcxx"))

    return analysistest.end(env)

cxx_compiler_test = analysistest.make(_cxx_compiler_test_impl)
