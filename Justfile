set shell := ["bash", "-euo", "pipefail", "-c"]
set windows-shell := ["bash.exe", "-euo", "pipefail", "-c"]

bazel := env("BAZELISK", env("BAZEL", "bazelisk"))

# List available recipes.
default:
    @just --list

# Run buildifier format/lint test.
lint:
    {{bazel}} test buildifier:buildifier_test

# Build all targets.
build:
    {{bazel}} build //...

# Run all tests.
test:
    {{bazel}} test //...

# Build documentation.
docs:
    {{bazel}} build //docs:api_html
    {{bazel}} build //docs:guide_html

# Interactively repin selected Stackage snapshot repositories.
# Pass -i/--interactive to force GHC version prompt even when GHC_VERSION is set.
repin *args:
    ./scripts/repin.sh {{args}}

# CI entrypoint. Set DOCS=1 to also build docs.
ci: test
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ "${DOCS:-0}" == "1" ]]; then
        just docs
    fi
