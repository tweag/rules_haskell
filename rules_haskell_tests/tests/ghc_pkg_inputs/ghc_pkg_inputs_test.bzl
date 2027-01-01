load("@bazel_skylib//lib:unittest.bzl", "analysistest", "asserts")

def _is_used_by_ghc_pkg(file):
    return file.is_source and (
        file.basename in ["package.cache", "settings"] or
        file.extension in ["dylib", "so"] or
        file.path.endswith("/lib/bin/ghc-pkg")
    )

def _ghc_pkg_inputs_test_impl(ctx):
    env = analysistest.begin(ctx)

    # The compiler has the whole libdir as an input. No action has these files
    # when GHC is installed globally.
    ghc_files = {
        action.mnemonic: sorted([file.path for file in action.inputs.to_list() if _is_used_by_ghc_pkg(file)])
        for action in analysistest.target_actions(env)
        if action.mnemonic.startswith("HaskellBuildLibrary") or action.mnemonic == "HaskellRegisterPackage"
    }
    registered = ghc_files.pop("HaskellRegisterPackage")
    asserts.equals(env, ghc_files.values(), [registered])

    return analysistest.end(env)

ghc_pkg_inputs_test = analysistest.make(_ghc_pkg_inputs_test_impl)
