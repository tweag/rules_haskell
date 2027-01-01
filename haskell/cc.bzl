"""Interop with cc_* rules

These rules are deprecated.
"""

load(
    "@rules_cc//cc:action_names.bzl",
    "CPP_LINK_EXECUTABLE_ACTION_NAME",
    "CPP_LINK_STATIC_LIBRARY_ACTION_NAME",
    "C_COMPILE_ACTION_NAME",
)
load("@rules_cc//cc:defs.bzl", "CcInfo", "cc_common")
load("@rules_cc//cc:find_cc_toolchain.bzl", "find_cc_toolchain")
load("@rules_cc//cc/common:cc_shared_library_info.bzl", "CcSharedLibraryInfo")
load(
    "//haskell:providers.bzl",
    "HaskellInfo",
)
load(":private/cc_libraries.bzl", "deps_HaskellCcLibrariesInfo", "get_cc_libraries")
load(":private/path_utils.bzl", "darwin_tool")

CcInteropInfo = provider(
    doc = "Information needed for interop with cc rules.",
    fields = {
        "tools": "Tools from the CC toolchain",
        "env": "Dictionary with environment variables to call the CC toolchain",
        # See the following for why this is needed:
        # https://stackoverflow.com/questions/52769846/custom-c-rule-with-the-cc-common-api
        "files": "Files for all tools (input to any action that uses tools)",
        "manifests": "Input manifests for all tools (input to any action that uses tools)",
        "hdrs": "CC headers",
        "cpp_flags": "Preprocessor flags",
        "compiler_flags": "Flags for compilation",
        "linker_flags": "Flags to forward to the linker",
        "include_args": "Extra include dirs",
        "cc_libraries_info": "HaskellCcLibrariesInfo",
        "cc_libraries": "depset, C libraries from direct cc_library dependencies (deprecated, use cc_libraries_direct).",
        "cc_libraries_direct": "depset, C libraries from direct dependencies, including cc_shared_library.",
        "transitive_libraries": "depset, C and Haskell libraries from transitive linking dependencies.",
        "plugin_libraries": "depset, C and Haskell libraries from transitive plugin dependencies.",
        "setup_libraries": "depset, C and Haskell libraries from Cabal setup dependencies.",
    },
)

def cc_interop_info(ctx, override_cc_toolchain = None):
    """Gather information from any CC dependencies.

    *Internal function - do not use.*

    Args:
      ctx: Rule context.

    Returns:
      CcInteropInfo: Information needed for CC interop.
    """
    ccs = [dep[CcInfo] for dep in ctx.attr.deps if CcInfo in dep and HaskellInfo not in dep]
    cc_shared_libraries = [dep[CcSharedLibraryInfo] for dep in ctx.attr.deps if CcSharedLibraryInfo in dep]

    hdrs = []
    include_args = []
    cpp_flags = []
    for cc in ccs:
        cc_ctx = cc.compilation_context
        hdrs.append(cc_ctx.headers)
        include_args.extend(["-I" + include for include in cc_ctx.includes.to_list()])
        cpp_flags.extend(
            [
                "-D" + define
                for define in cc_ctx.defines.to_list()
            ] + [
                f
                for include in cc_ctx.quote_includes.to_list()
                for f in ["-iquote", include]
            ] + [
                f
                for include in cc_ctx.system_includes.to_list()
                for f in ["-isystem", include]
            ],
        )

    hdrs = depset(transitive = hdrs)

    # XXX: protobuf is passing a "patched ctx"
    # which includes the real ctx as "real_ctx"
    real_ctx = getattr(ctx, "real_ctx", ctx)

    # Asterius does not behave as other ghc cross compilers yet and
    # relies on a cc toolchain targeting the exec platform .
    cc_toolchain = override_cc_toolchain or find_cc_toolchain(real_ctx)

    feature_configuration = cc_common.configure_features(
        ctx = real_ctx,
        cc_toolchain = cc_toolchain,
        requested_features = ctx.features,
        unsupported_features = ctx.disabled_features,
    )
    compile_variables = cc_common.create_compile_variables(
        feature_configuration = feature_configuration,
        cc_toolchain = cc_toolchain,
    )
    compiler_flags = cc_common.get_memory_inefficient_command_line(
        feature_configuration = feature_configuration,
        action_name = C_COMPILE_ACTION_NAME,
        variables = compile_variables,
    )
    link_variables = cc_common.create_link_variables(
        feature_configuration = feature_configuration,
        cc_toolchain = cc_toolchain,
        is_linking_dynamic_library = False,
        is_static_linking_mode = True,
    )
    linker_flags = cc_common.get_memory_inefficient_command_line(
        feature_configuration = feature_configuration,
        # See https://github.com/bazelbuild/bazel/issues/6876
        action_name = CPP_LINK_EXECUTABLE_ACTION_NAME,
        variables = link_variables,
    )
    real_cc_path = cc_common.get_tool_for_action(
        feature_configuration = feature_configuration,
        action_name = C_COMPILE_ACTION_NAME,
    )

    # Generate cc wrapper script on Darwin that adjusts load commands.
    hs_toolchain = ctx.toolchains["@rules_haskell//haskell:toolchain"]
    cc_wrapper = hs_toolchain.cc_wrapper

    tools = {
        "ar": cc_toolchain.ar_executable,
        "cc": cc_wrapper,
        "ld": cc_toolchain.ld_executable,
        "cpp": cc_toolchain.preprocessor_executable,
        "nm": cc_toolchain.nm_executable,
        "strip": cc_toolchain.strip_executable,
    }

    env = {}
    if hs_toolchain.is_darwin:
        # Toolchains on darwin usually archive with a kind of libtool. Since we
        # call ar directly, override it.
        # Upstream ticket: https://github.com/bazelbuild/bazel/issues/5127.
        #
        # Bazel 7 and 8 make up ar_executable if the toolchain only names its
        # tools by action, so ask for the action.
        archiver = cc_common.get_tool_for_action(
            feature_configuration = feature_configuration,
            action_name = CPP_LINK_STATIC_LIBRARY_ACTION_NAME,
        )
        for name in ["ar", "otool", "install_name_tool"]:
            tools[name] = darwin_tool(archiver, name, cc_toolchain.all_files)

        env["CC_WRAPPER_PLATFORM"] = "darwin"
    elif hs_toolchain.is_windows:
        env["CC_WRAPPER_PLATFORM"] = "windows"
    else:
        env["CC_WRAPPER_PLATFORM"] = "linux"

    env["CC_WRAPPER_CC_PATH"] = real_cc_path
    env["CC_WRAPPER_PATH"] = cc_wrapper.executable.path
    env["CC_WRAPPER_CPU"] = cc_toolchain.cpu

    if cc_wrapper.as_tool.runfiles_manifest:
        env["CC_WRAPPER_MANIFEST"] = cc_wrapper.as_tool.runfiles_manifest.path

    # An Xcode cc toolchain (apple_support's wrapped_clang) reads DEVELOPER_DIR
    # and SDKROOT. Bazel fills both in for local darwin spawns only when the
    # action env names the Xcode and SDK versions, as native cc actions do.
    # Only toolchains that name the Xcode version in their own action
    # environment need this. Others, e.g. a nixpkgs toolchain, do not use
    # Xcode, and with them Bazel would resolve a default SDK version that does
    # not exist on the machine and fail the action.
    toolchain_env = cc_common.get_environment_variables(
        feature_configuration = feature_configuration,
        action_name = C_COMPILE_ACTION_NAME,
        variables = compile_variables,
    )
    xcode_config = getattr(real_ctx.attr, "_xcode_config", None)
    if hs_toolchain.is_darwin and xcode_config and "XCODE_VERSION_OVERRIDE" in toolchain_env:
        xcode_config = xcode_config[apple_common.XcodeVersionConfig]
        if xcode_config.xcode_version() != None:
            env.update(apple_common.apple_host_system_env(xcode_config))
            env.update(apple_common.target_apple_env(xcode_config, apple_common.platform.macos))

            # GHC's rts/ghc_ffi.h includes "ffi.h", which the macOS SDK keeps
            # under usr/include/ffi. -iwithsysroot resolves it against the SDK
            # the Xcode toolchain passes as its sysroot.
            compiler_flags = compiler_flags + ["-iwithsysroot/usr/include/ffi"]

    cc_libraries_info = deps_HaskellCcLibrariesInfo(
        ctx.attr.deps + getattr(ctx.attr, "plugins", []) + getattr(ctx.attr, "setup_deps", []),
    )

    transitive_libraries = _transitive_libraries_from_attr(ctx, "deps")
    plugin_libraries = _transitive_libraries_from_attr(ctx, "plugins")
    setup_libraries = _transitive_libraries_from_attr(ctx, "setup_deps")

    # Collect direct libraries from CcInfo only (for backward compatibility)
    direct_libraries_from_cc_info = [lib for li in cc_common.merge_cc_infos(cc_infos = ccs).linking_context.linker_inputs.to_list() for lib in li.libraries]

    # Also include libraries from CcSharedLibraryInfo
    direct_libraries_all = list(direct_libraries_from_cc_info)
    direct_libraries_all.extend([lib for info in cc_shared_libraries for lib in info.linker_input.libraries])

    return CcInteropInfo(
        tools = struct(**tools),
        env = env,
        hdrs = hdrs.to_list(),
        cpp_flags = cpp_flags,
        include_args = include_args,
        compiler_flags = compiler_flags,
        # XXX this might not be the right set of flags for all situations,
        # but this will anyways all be replaced (once implemented) by
        # https://github.com/bazelbuild/bazel/issues/4571.
        linker_flags = linker_flags,
        cc_libraries_info = cc_libraries_info,
        cc_libraries = get_cc_libraries(cc_libraries_info, direct_libraries_from_cc_info),
        cc_libraries_direct = get_cc_libraries(cc_libraries_info, direct_libraries_all),
        transitive_libraries = transitive_libraries,
        plugin_libraries = plugin_libraries,
        setup_libraries = setup_libraries,
    )

def ghc_cc_program_args(hs, cc, ld):
    """Returns the -pgm* flags required to override cc.

    Args:
      hs: HaskellContext
      cc: string, path to the C compiler (cc_wrapper).
      ld: string, path to the linker (ld).

    Returns:
      list of string, GHC arguments.
    """
    args = [
        # GHC uses C compiler for assembly, linking and preprocessing as well.
        "-pgma",
        cc,
        "-pgmc",
        cc,
        "-pgml",
        cc,
        # Setting -pgm* flags explicitly has the unfortunate side effect
        # of resetting any program flags in the GHC settings file. So we
        # restore them here. See
        # https://ghc.haskell.org/trac/ghc/ticket/7929.
        #
        # Since GHC 8.8 the semantics of `-optP` have changed and these flags
        # are now also forwarded to `cc` via `-Xpreprocessor`, which breaks the
        # default flags `-E -undef -traditional`. GHC happens to word split the
        # argument to `-pgmP` which allows to pass these flags to `gcc` itself
        # as the preprocessor. See
        # https://gitlab.haskell.org/ghc/ghc/issues/17185#note_261599.
        "-pgmP",
        cc + " -E -undef -traditional",
        "-optc-fno-stack-protector",
    ]
    if hs.toolchain.numeric_version >= [9, 4, 1]:
        args.append("-pgml-supports-no-pie")
    elif hs.toolchain.numeric_version >= [8, 10, 3]:
        args.append("-pgmc-supports-no-pie")

    if hs.toolchain.is_windows and hs.toolchain.numeric_version >= [9, 4, 1]:
        pass
    elif hs.toolchain.numeric_version >= [9, 0, 1]:
        args.extend([
            "-pgmlm",
            ld,
            "-optlm",
            "-r",
        ])
    return args

def _transitive_libraries_from_attr(ctx, attr_name):
    cc_infos = [
        input[CcInfo]
        for input in getattr(ctx.attr, attr_name, [])
        if CcInfo in input
    ]
    cc_shared_library_infos = [
        input[CcSharedLibraryInfo]
        for input in getattr(ctx.attr, attr_name, [])
        if CcSharedLibraryInfo in input
    ]
    linker_inputs = cc_common.merge_cc_infos(cc_infos = cc_infos).linking_context.linker_inputs.to_list() + [info.linker_input for info in cc_shared_library_infos]
    return [lib for li in linker_inputs for lib in li.libraries]
