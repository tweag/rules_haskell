"""Tests for the rpath rewriting of cc_wrapper on Linux."""

import importlib.machinery
import importlib.util
import os
import sys
import tempfile
import unittest

from python.runfiles import runfiles

TEMPLATE = sys.argv.pop(1)


def load_cc_wrapper(platform):
    os.environ["CC_WRAPPER_PLATFORM"] = platform
    path = runfiles.Create().Rlocation(TEMPLATE)
    loader = importlib.machinery.SourceFileLoader("cc_wrapper_" + platform, path)
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class OriginRpathTest(unittest.TestCase):
    def setUp(self):
        self.execroot = os.path.realpath(tempfile.mkdtemp())
        self.addCleanup(os.rmdir, self.execroot)
        self.cwd = os.getcwd()
        os.chdir(self.execroot)
        self.addCleanup(os.chdir, self.cwd)
        os.environ.pop("RULES_HASKELL_EXEC_ROOT", None)
        os.environ.pop("RULES_HASKELL_LIBDIR_PATH", None)
        self.linux = load_cc_wrapper("linux")

    def test_execroot_rpath_is_relative_to_origin(self):
        rpath = os.path.join(self.execroot, "external/toolchain/lib")
        self.assertEqual(
            self.linux.origin_rpath(rpath, "bazel-out/k8-fastbuild/bin/pkg/libfoo.so"),
            "$ORIGIN/../../../../external/toolchain/lib",
        )

    def test_execroot_from_environment(self):
        os.environ["RULES_HASKELL_EXEC_ROOT"] = self.execroot
        self.addCleanup(os.environ.pop, "RULES_HASKELL_EXEC_ROOT")
        rpath = os.path.join(self.execroot, "bazel-out/k8-fastbuild/bin/lib")
        self.assertEqual(
            self.linux.origin_rpath(rpath, "bazel-out/k8-fastbuild/bin/pkg/libfoo.so"),
            "$ORIGIN/../lib",
        )

    def test_rpath_outside_execroot_is_kept(self):
        self.assertEqual(
            self.linux.origin_rpath("/usr/lib", "bazel-out/k8-fastbuild/bin/libfoo.so"),
            "/usr/lib",
        )

    def test_sibling_of_execroot_is_kept(self):
        rpath = self.execroot + "-other/lib"
        self.assertEqual(
            self.linux.origin_rpath(rpath, "bazel-out/k8-fastbuild/bin/libfoo.so"),
            rpath,
        )

    def test_relative_rpath_is_relative_to_origin(self):
        self.assertEqual(
            self.linux.origin_rpath("external/toolchain/lib", "bazel-out/k8-fastbuild/bin/pkg/libfoo.so"),
            "$ORIGIN/../../../../external/toolchain/lib",
        )

    def test_resolved_ghc_libdir_is_relative_to_origin(self):
        with tempfile.TemporaryDirectory() as resolved, tempfile.TemporaryDirectory() as execroot:
            os.makedirs(os.path.join(execroot, "external/ghc/lib"))
            with open(os.path.join(resolved, "settings"), "w"):
                pass
            os.symlink(
                os.path.join(resolved, "settings"),
                os.path.join(execroot, "external/ghc/lib/settings"),
            )
            os.environ["RULES_HASKELL_LIBDIR_PATH"] = "external/ghc/lib"
            self.addCleanup(os.environ.pop, "RULES_HASKELL_LIBDIR_PATH")
            os.environ["RULES_HASKELL_EXEC_ROOT"] = execroot
            self.addCleanup(os.environ.pop, "RULES_HASKELL_EXEC_ROOT")
            output = os.path.relpath(os.path.join(execroot, "bazel-out/k8-fastbuild/bin/pkg/libfoo.so"))
            self.assertEqual(
                self.linux.origin_rpath(os.path.join(os.path.realpath(resolved), "x86_64-linux-ghc"), output),
                "$ORIGIN/../../../../external/ghc/lib/x86_64-linux-ghc",
            )

    def assert_rpath_for(self, target, output, directory):
        with self.subTest(output=output, directory=directory):
            self.assertIn(target, [
                os.path.normpath(rpath.replace("$ORIGIN", directory))
                for rpath in self.linux.origin_rpaths("external/ghc/lib", output)
            ])

    def test_rpaths_for_all_directories(self):
        bin_dir = "bazel-out/k8-fastbuild/bin"
        for output, installed in [
            # haskell_library, in a package and in the root package
            ("pkg/libfoo.so", "pkg"),
            ("libfoo.so", "."),
            # haskell_cabal_library, and one with a sublibrary_name
            ("pkg/foo/build/libfoo.so", "pkg/_install/lib"),
            ("pkg/foo/build/sub/libfoo.so", "pkg/_install/lib"),
        ]:
            for directory in [installed, "_solib_k8", "_solib_k8/Upkg"]:
                self.assert_rpath_for("external/ghc/lib", bin_dir + "/" + output, os.path.join(bin_dir, directory))
                self.assert_rpath_for("ghc/lib", bin_dir + "/" + output, os.path.join("_main", directory))

    def test_rpaths_for_external_repository(self):
        bin_dir = "bazel-out/k8-fastbuild/bin/"
        for repository in ["external/repo", "external/repo/pkg"]:
            output = bin_dir + repository + "/libfoo.so"
            self.assert_rpath_for("external/ghc/lib", output, bin_dir + repository)
            self.assert_rpath_for("ghc/lib", output, repository.replace("external/", "", 1))

    def test_absolute_rpath_outside_of_execroot_is_kept(self):
        self.assertEqual(self.linux.origin_rpaths("/usr/lib", "bazel-out/k8-fastbuild/bin/libfoo.so"), ["/usr/lib"])

    def test_origin_rpath_is_kept(self):
        self.assertEqual(
            self.linux.origin_rpath("$ORIGIN/../lib", "bazel-out/k8-fastbuild/bin/libfoo.so"),
            "$ORIGIN/../lib",
        )

    def test_temporary_output_is_kept(self):
        rpath = os.path.join(self.execroot, "external/toolchain/lib")
        output = os.path.join(tempfile.gettempdir(), "ghc123/libfoo.so")
        self.assertEqual(self.linux.origin_rpath(rpath, output), rpath)

    def test_other_platforms_are_kept(self):
        rpath = os.path.join(self.execroot, "external/toolchain/lib")
        darwin = load_cc_wrapper("darwin")
        self.assertEqual(
            darwin.origin_rpath(rpath, "bazel-out/k8-fastbuild/bin/libfoo.dylib"),
            rpath,
        )


if __name__ == "__main__":
    unittest.main()
