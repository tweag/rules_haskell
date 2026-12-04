"""Tests for finding the cc through the runfiles in cc_wrapper."""

import importlib.machinery
import importlib.util
import os
import sys
import tempfile
import unittest
from unittest import mock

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


class FindCcTest(unittest.TestCase):
    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.cwd = os.getcwd()
        # Run from an empty directory so that CC is not directly a file.
        os.chdir(self.dir.name)
        self.addCleanup(os.chdir, self.cwd)
        self.manifest = os.path.join(self.dir.name, "MANIFEST")

    def find_cc(self, platform, cc, entries):
        """Run find_cc with a runfiles manifest that maps the given entries."""
        with open(self.manifest, "w") as f:
            for key, target in entries.items():
                f.write("{} {}\n".format(key, target))
        module = load_cc_wrapper(platform)
        module.WORKSPACE = "workspace"
        module.CC = cc
        with mock.patch.object(
            module.bazel_runfiles,
            "Create",
            lambda: module.bazel_runfiles.CreateManifestBased(self.manifest),
        ):
            return module.find_cc()

    def test_cc_in_main_repository(self):
        self.assertEqual(
            self.find_cc("linux", "tools/cc", {"workspace/tools/cc": "/real/cc"}),
            "/real/cc",
        )

    def test_cc_in_external_repository(self):
        self.assertEqual(
            self.find_cc(
                "linux",
                "external/llvm/bin/clang",
                {"llvm/bin/clang": "/real/clang"},
            ),
            "/real/clang",
        )

    def test_cc_in_external_repository_on_windows(self):
        self.assertEqual(
            self.find_cc(
                "windows",
                "external/llvm/bin/clang",
                {"llvm/bin/clang.exe": "/real/clang.exe"},
            ),
            "/real/clang.exe",
        )

    def test_missing_cc_exits(self):
        with self.assertRaises(SystemExit):
            self.find_cc("linux", "external/llvm/bin/clang", {})


if __name__ == "__main__":
    unittest.main()
