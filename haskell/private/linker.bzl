"""Support for the `linker` attribute of the Haskell toolchain and rules.

GHC links through the C compiler: the `-pgml` flag points it at the C
compiler, see `ghc_cc_program_args`. It does so for the executables and
libraries it builds, but also during compilation, when Template Haskell or
GHCi need to load code into the interpreter and GHC links a temporary shared
library for that.

The C compiler, in turn, runs the linker that it finds as `ld` in its
program search path. Its `-B<dir>` flag puts `<dir>` first on that path. With
`-fuse-ld=<name>` it looks for `ld.<name>` instead.

To use a custom linker, we therefore create a directory that contains the
linker under each of these names, and pass `-optl-B<dir>` to GHC. GHC passes
`-optl` flags to every C compiler invocation that links, including the
temporary libraries for Template Haskell. Providing every `ld.<name>` makes the
choice hold even if some other flag selects a linker with `-fuse-ld`, such as
the link flags of the Bazel C++ toolchain. Those link flags may also contain
other `-B` flags, and the first `-B` wins, so our flag must come before them.
"""

# The names under which GCC and Clang look up the linker.
_LINKER_NAMES = ["ld", "ld.bfd", "ld.gold", "ld.lld", "ld.mold"]

def haskell_linker_info(ctx, linker, name):
    """Create the `-B` directory for a custom linker.

    Args:
      ctx: Rule context.
      linker: Target, the linker executable, in the exec configuration. Or `None`.
      name: string, a name for the directory, unique within the package.

    Returns:
      `None` if `linker` is `None`. Otherwise a struct with the fields:
        dir: string, the path of the directory, relative to the execroot.
        ld: File, the linker under the name `ld` in the directory, to locate
          the directory in runfiles.
        files: depset of File, the linker names in the directory.
        files_to_run: FilesToRunProvider of the linker, a tool for every
          action that uses the directory.
        runfiles: runfiles of the linker, for every executable that uses the
          directory.
    """
    if not linker:
        return None
    default_info = linker[DefaultInfo]
    files_to_run = default_info.files_to_run
    links = []
    for linker_name in _LINKER_NAMES:
        link = ctx.actions.declare_file("{}/{}".format(name, linker_name))
        ctx.actions.symlink(
            output = link,
            target_file = files_to_run.executable,
            is_executable = True,
        )
        links.append(link)
    return struct(
        dir = links[0].dirname,
        ld = links[0],
        files = depset(links),
        files_to_run = files_to_run,
        runfiles = default_info.default_runfiles,
    )
