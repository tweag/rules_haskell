load("@rules_cc//cc:action_names.bzl", "CPP_LINK_EXECUTABLE_ACTION_NAME")
load("@rules_cc//cc:cc_toolchain_config_lib.bzl", "feature", "flag_group", "flag_set", "tool_path")
load("@rules_cc//cc:defs.bzl", "cc_common", "cc_toolchain")

def _cc_toolchain_config_impl(ctx):
    return cc_common.create_cc_toolchain_config_info(
        ctx = ctx,
        toolchain_identifier = ctx.label.name,
        target_system_name = "local",
        target_cpu = "local",
        target_libc = "local",
        compiler = "local",
        tool_paths = [
            tool_path(name = name, path = "/usr/bin/" + name)
            for name in ["ar", "cpp", "gcc", "gcov", "ld", "nm", "objdump", "strip"]
        ],
        features = [feature(
            name = "linker_flags",
            enabled = True,
            flag_sets = [flag_set(
                actions = [CPP_LINK_EXECUTABLE_ACTION_NAME],
                flag_groups = [flag_group(flags = ctx.attr.linker_flags)],
            )],
        )],
    )

_cc_toolchain_config = rule(
    _cc_toolchain_config_impl,
    attrs = {"linker_flags": attr.string_list()},
    provides = [CcToolchainConfigInfo],
)

def linker_flags_toolchain(name, linker_flags):
    """Defines a cc toolchain with the given linker flags. It can't build anything.

    Libraries that are not testonly use it too, so it can't be testonly.
    """
    _cc_toolchain_config(
        name = name + "-config",
        testonly = False,
        linker_flags = linker_flags,
    )
    native.filegroup(
        name = name + "-files",
        testonly = False,
    )
    cc_toolchain(
        name = name + "-cc",
        testonly = False,
        all_files = name + "-files",
        compiler_files = name + "-files",
        dwp_files = name + "-files",
        linker_files = name + "-files",
        objcopy_files = name + "-files",
        strip_files = name + "-files",
        toolchain_config = name + "-config",
        visibility = ["//visibility:public"],
    )
    native.toolchain(
        name = name,
        toolchain = name + "-cc",
        toolchain_type = "@bazel_tools//tools/cpp:toolchain_type",
    )
