"""Tests for how the cc_wrapper templates locate the actual C compiler."""

import importlib.machinery
import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

from python.runfiles import runfiles

PY_TEMPLATE = sys.argv.pop(1)
SH_TEMPLATE = sys.argv.pop(1)
RUNFILES_BASH = "bazel_tools/tools/bash/runfiles/runfiles.bash"
WORKSPACE = "workspace"


def rlocation(path):
    return runfiles.Create().Rlocation(path)


def load_cc_wrapper(platform):
    os.environ["CC_WRAPPER_PLATFORM"] = platform
    path = rlocation(PY_TEMPLATE)
    loader = importlib.machinery.SourceFileLoader("cc_wrapper_" + platform, path)
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class FindCcTestCase(unittest.TestCase):
    """Runs the wrapper from an empty directory with a runfiles manifest."""

    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        # Run from an empty directory so that CC is not directly a file.
        self.workdir = os.path.join(self.dir.name, "work")
        os.mkdir(self.workdir)
        self.manifest = os.path.join(self.dir.name, "MANIFEST")

    def write_manifest(self, entries):
        with open(self.manifest, "w") as f:
            for key, target in entries.items():
                f.write("{} {}\n".format(key, target))


class PythonFindCcTest(FindCcTestCase):
    def find_cc(self, platform, cc, entries):
        """Run find_cc with a runfiles manifest that maps the given entries."""
        self.write_manifest(entries)
        module = load_cc_wrapper(platform)
        module.WORKSPACE = WORKSPACE
        module.CC = cc
        cwd = os.getcwd()
        os.chdir(self.workdir)
        self.addCleanup(os.chdir, cwd)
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

    def touch(self, path):
        with open(path, "w"):
            pass

    def test_windows_finds_compiler_without_exe_suffix(self):
        cc = os.path.join(self.dir.name, "gcc")
        self.touch(cc + ".exe")
        self.assertEqual(self.find_cc("windows", cc, {}), cc + ".exe")

    def test_windows_keeps_exe_suffix(self):
        cc = os.path.join(self.dir.name, "gcc.exe")
        self.touch(cc)
        self.assertEqual(self.find_cc("windows", cc, {}), cc)

    def test_existing_path_is_kept(self):
        cc = os.path.join(self.dir.name, "gcc")
        self.touch(cc)
        self.touch(cc + ".exe")
        self.assertEqual(self.find_cc("windows", cc, {}), cc)
        self.assertEqual(self.find_cc("linux", cc, {}), cc)


class BashFindCcTest(FindCcTestCase):
    """Tests the Bash wrapper, which Windows exec platforms use."""

    def setUp(self):
        # The wrapper uses namerefs, which macOS's /bin/bash 3.2 lacks. The
        # MSYS2 Bash that runs it on Windows is new enough.
        if subprocess.run(["bash", "-c", "declare -n ref=x"]).returncode != 0:
            self.skipTest("bash does not support namerefs (needs Bash 4.3)")
        super().setUp()
        # A stand-in compiler that reports that it was called.
        self.fake_cc = os.path.join(self.dir.name, "fake_cc")
        with open(self.fake_cc, "w") as f:
            f.write('#!/bin/sh\necho "fake cc called"\n')
        os.chmod(self.fake_cc, 0o755)

    def run_wrapper(self, cc, runfiles_keys):
        """Run the wrapper with the given runfiles mapped to the fake cc."""
        entries = {RUNFILES_BASH: os.path.realpath(rlocation(RUNFILES_BASH))}
        entries.update({key: self.fake_cc for key in runfiles_keys})
        self.write_manifest(entries)
        with open(rlocation(SH_TEMPLATE)) as f:
            script = f.read()
        script = script.replace("{:cc:}", cc).replace("{:workspace:}", WORKSPACE)
        wrapper = os.path.join(self.dir.name, "cc_wrapper.sh")
        with open(wrapper, "w") as f:
            f.write(script)
        # Only the test's own manifest may be used to find runfiles.
        env = {
            k: v
            for k, v in os.environ.items()
            if not k.startswith("RUNFILES_") and k != "JAVA_RUNFILES"
        }
        env["RUNFILES_MANIFEST_FILE"] = self.manifest
        return subprocess.run(
            ["bash", wrapper, "-c", "main.c"],
            cwd=self.workdir,
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            universal_newlines=True,
        )

    def assertCalledFakeCc(self, result):
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "fake cc called\n")

    def test_cc_in_main_repository(self):
        self.assertCalledFakeCc(self.run_wrapper("tools/cc", ["workspace/tools/cc"]))

    def test_cc_in_external_repository(self):
        self.assertCalledFakeCc(
            self.run_wrapper("external/llvm/bin/clang", ["llvm/bin/clang"])
        )

    def test_cc_in_external_repository_with_exe_suffix(self):
        self.assertCalledFakeCc(
            self.run_wrapper("external/llvm/bin/clang", ["llvm/bin/clang.exe"])
        )

    def test_missing_cc_fails(self):
        result = self.run_wrapper("external/llvm/bin/clang", [])
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("CC not found 'external/llvm/bin/clang'.", result.stderr)


if __name__ == "__main__":
    unittest.main()
