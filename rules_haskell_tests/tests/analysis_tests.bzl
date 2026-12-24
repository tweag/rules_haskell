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

def _no_profiling_inputs_test_impl(ctx):
    env = analysistest.begin(ctx)

    actions = [a for a in analysistest.target_actions(env) if a.mnemonic == ctx.attr.mnemonic]
    asserts.true(env, len(actions) > 0, "Expected a {} action.".format(ctx.attr.mnemonic))
    for action in actions:
        profiling_inputs = [
            f.path
            for f in action.inputs.to_list()
            if f.extension == "p_hi" or f.basename.endswith("_p.a")
        ]
        asserts.equals(env, [], profiling_inputs, "Expected no profiling files among the inputs outside of dbg mode.")

    return analysistest.end(env)

no_profiling_inputs_test = analysistest.make(
    _no_profiling_inputs_test_impl,
    attrs = {
        "mnemonic": attr.string(
            doc = "Check the inputs of the actions with this mnemonic.",
            mandatory = True,
        ),
    },
    config_settings = {
        "//command_line_option:compilation_mode": "fastbuild",
    },
)
