load("@bazel_skylib//lib:paths.bzl", "paths")
load("@rules_python//python:defs.bzl", "py_binary")

# Note [Running Setup.hs when cross-compiling]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# When cross compiling we interpret Setup.hs in the execution
# platform. In order to achieve this, we provide a runghc of a
# toolchain targeting the execution platform.
#
# Producing a runghc wrapper with a custom rule, as defined here,
# allows to use it in rules which are using a Haskell toolchain for
# the target platform.
#

def _runghc_wrapper_impl(ctx):
    hs_toolchain = ctx.toolchains["@rules_haskell//haskell:toolchain"]

    f = hs_toolchain.tools.runghc
    runghc_runfile_path = paths.join(f.owner.workspace_name, f.owner.package, f.owner.name)
    runghc_wrapper_file = ctx.actions.declare_file(ctx.label.name)
    ctx.actions.write(
        output = runghc_wrapper_file,
        content = """\
#!/usr/bin/env python3

import os
import subprocess
import sys
from python.runfiles import runfiles

r = runfiles.Create()

# Get the correct location first
ghc_location = r.Rlocation("{runghc}")

# Clear out the environment so that downstream tools don't use the wrong
# runfiles environment. See the comment in cabal_wrapper.py for more details.
if "RUNFILES_DIR" in os.environ:
    del os.environ["RUNFILES_DIR"]
if "RUNFILES_MANIFEST_FILE" in os.environ:
    del os.environ["RUNFILES_MANIFEST_FILE"]

subprocess.run([ghc_location] + sys.argv[1:], check=True)
""".format(runghc = runghc_runfile_path),
        is_executable = True,
    )

    return [DefaultInfo(
        executable = runghc_wrapper_file,
        # Not the cc_wrapper: the Cabal rules list it as a tool of its own. Here,
        # it would stage every file of the cc toolchain a second time.
        runfiles = ctx.runfiles(
            files = [runghc_wrapper_file, hs_toolchain.tools.runghc],
        ),
    )]

_runghc_wrapper = rule(
    executable = True,
    implementation = _runghc_wrapper_impl,
    toolchains = ["@rules_haskell//haskell:toolchain"],
    doc = """Produces the runghc wrapper script.""",
)

def runghc(name, **kwargs):
    _runghc_wrapper(name = name + ".py")
    py_binary(
        name = name,
        srcs = [name + ".py"],
        data = [name + ".py"],
        legacy_create_init = 0,
        srcs_version = "PY3",
        python_version = "PY3",
        deps = [
            "@rules_python//python/runfiles",
        ],
        **kwargs
    )
