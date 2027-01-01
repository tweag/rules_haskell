load(
    "@bazel_skylib//lib:unittest.bzl",
    "asserts",
    unit = "unittest",
)
load("@rules_haskell//haskell:private/cabal_resource_set.bzl", "cabal_resource_set")
load("@rules_haskell//haskell:private/list.bzl", "list")
load("@rules_haskell//haskell:private/path_utils.bzl", "create_rpath_entry", "darwin_tool", "parent_dir_path")

def parent_dir_path_test_impl(ctx):
    env = unit.begin(ctx)
    asserts.equals(
        env,
        expected = ctx.attr.output,
        actual = parent_dir_path(ctx.attr.filename),
    )
    return unit.end(env)

parent_dir_path_test = unit.make(
    parent_dir_path_test_impl,
    attrs = {
        "filename": attr.string(),
        "output": attr.string_list(),
    },
)

def create_rpath_entry_test_impl(ctx):
    env = unit.begin(ctx)
    asserts.equals(
        env,
        expected = ctx.attr.output,
        actual = create_rpath_entry(
            struct(
                short_path = ctx.attr.binary_short_path,
            ),
            struct(
                short_path = ctx.attr.dependency_short_path,
            ),
            keep_filename = ctx.attr.keep_filename,
            prefix = ctx.attr.prefix,
        ),
    )
    return unit.end(env)

create_rpath_entry_test = unit.make(
    create_rpath_entry_test_impl,
    attrs = {
        "binary_short_path": attr.string(),
        "dependency_short_path": attr.string(),
        "keep_filename": attr.bool(default = False, mandatory = False),
        "prefix": attr.string(default = "", mandatory = False),
        "output": attr.string(),
    },
)

def compare_x(el):
    return el.x

def dedup_on_test_impl(ctx):
    env = unit.begin(ctx)
    asserts.equals(
        env,
        expected = [],
        actual = list.dedup_on(compare_x, []),
    )
    asserts.equals(
        env,
        expected = [struct(x = 3)],
        actual = list.dedup_on(
            compare_x,
            [struct(x = 3), struct(x = 3), struct(x = 3)],
        ),
    )
    asserts.equals(
        env,
        expected = [struct(x = 3), struct(x = 4), struct(x = 5)],
        actual = list.dedup_on(
            compare_x,
            [struct(x = 3), struct(x = 4), struct(x = 3), struct(x = 5), struct(x = 3)],
        ),
    )
    return unit.end(env)

dedup_on_test = unit.make(dedup_on_test_impl)

def cabal_resource_set_test_impl(ctx):
    env = unit.begin(ctx)

    # Bazel counts an action without a resource set as 250 MB; one cabal
    # Setup build peaks at up to 830 MB.
    for os in ["linux", "osx", "windows"]:
        asserts.equals(
            env,
            expected = {"cpu": 1, "memory": 1024},
            actual = cabal_resource_set(os, 1000),
        )
    return unit.end(env)

cabal_resource_set_test = unit.make(cabal_resource_set_test_impl)

def darwin_tool_test_impl(ctx):
    env = unit.begin(ctx)
    toolchain_files = depset([struct(path = "external/own_tools/otool")])
    for archiver, name, expected in [
        ("/usr/bin/libtool", "ar", "/usr/bin/ar"),
        ("/usr/bin/libtool", "otool", "/usr/bin/otool"),
        ("/nix/store/cctools/bin/arm64-ar", "ar", "/nix/store/cctools/bin/arm64-ar"),
        ("/nix/store/cctools/bin/ar", "otool", "/nix/store/cctools/bin/otool"),
        ("external/cc_config/libtool", "ar", "/usr/bin/ar"),
        ("external/cc_config/libtool", "install_name_tool", "/usr/bin/install_name_tool"),
        ("external/cc_config/apple-support-ar-wrapper", "ar", "/usr/bin/ar"),
        ("external/cc_config/apple-support-ar-wrapper", "otool", "/usr/bin/otool"),
        ("external/own_tools/libtool", "otool", "external/own_tools/otool"),
        ("external/llvm/bin/llvm-libtool-darwin", "ar", "external/llvm/bin/llvm-ar"),
        ("external/llvm/bin/llvm-ar", "install_name_tool", "external/llvm/bin/llvm-install-name-tool"),
    ]:
        asserts.equals(
            env,
            expected = expected,
            actual = darwin_tool(archiver, name, toolchain_files),
        )
    return unit.end(env)

darwin_tool_test = unit.make(darwin_tool_test_impl)
