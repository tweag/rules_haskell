load("@bazel_skylib//lib:sets.bzl", "sets")
load("@bazel_skylib//lib:unittest.bzl", "analysistest", "asserts")
load("@rules_cc//cc:defs.bzl", "CcInfo", "cc_common")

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

def _cc_toolchain_files_in_action_inputs_test_impl(ctx):
    env = analysistest.begin(ctx)

    target_under_test = analysistest.target_under_test(env)
    actions = [
        action
        for action in analysistest.target_actions(env)
        # Profiling (-c dbg) builds add a "Prof" suffix to the mnemonic.
        if action.mnemonic.startswith(ctx.attr.mnemonic)
    ]
    asserts.true(env, len(actions) > 0, "No {} action found.".format(ctx.attr.mnemonic))

    cc_files = ctx.attr._cc_toolchain[cc_common.CcToolchainInfo].all_files.to_list()
    asserts.true(env, len(cc_files) > 0, "The cc toolchain has no files, the test is vacuous.")

    for action in actions:
        inputs = sets.make(action.inputs.to_list())
        for f in cc_files:
            asserts.true(
                env,
                sets.contains(inputs, f),
                "Expected cc toolchain file {} to be an input of {} for {}, but it was missing.".format(
                    f.short_path,
                    action.mnemonic,
                    target_under_test.label,
                ),
            )

    return analysistest.end(env)

cc_toolchain_files_in_action_inputs_test = analysistest.make(
    _cc_toolchain_files_in_action_inputs_test_impl,
    attrs = {
        "mnemonic": attr.string(
            doc = "Mnemonic prefix of the actions to check.",
            mandatory = True,
        ),
        "_cc_toolchain": attr.label(
            default = Label("@rules_cc//cc:current_cc_toolchain"),
        ),
    },
    fragments = ["cpp"],
)
