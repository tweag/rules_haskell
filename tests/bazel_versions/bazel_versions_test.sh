#!/usr/bin/env bash
# Checks that the files that name the supported Bazel versions agree.
#
# Usage: bazel_versions_test.sh <bcr_bazel_versions.sh> <MODULE.bazel>
#            <.bcr/presubmit.yml> <haskell/private/versions.bzl>
set -euo pipefail

list=$1
module=$2
presubmit=$3
versions_bzl=$4

status=0
fail() {
    echo "FAIL: $*" >&2
    status=1
}

minimum=$(sed -n 's/^ *bazel_compatibility = \[">=\([0-9.]*\)"\],$/\1/p' "$module")
if [ -z "$minimum" ]; then
    echo "FAIL: $module has no bazel_compatibility = [\">=<version>\"]" >&2
    exit 1
fi

read -r -a versions <<<"$("$list" "$presubmit" | tr '\n' ' ')"
if [ "${#versions[@]}" -eq 0 ]; then
    fail "$presubmit lists no Bazel versions"
fi
for version in "${versions[@]}"; do
    if ! [[ $version =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
        fail "$presubmit lists \"$version\", which is not an exact version"
    fi
done
if [ "${versions[0]:-}" != "$minimum" ]; then
    fail "$presubmit starts with ${versions[0]:-nothing}, but bazel_compatibility with $minimum"
fi

first_supported=$(sed -n '/^SUPPORTED_BAZEL_VERSIONS = \[/{n;s/^ *"\([^"]*\)",$/\1/p;}' "$versions_bzl")
if [ "$first_supported" != "$minimum" ]; then
    fail "SUPPORTED_BAZEL_VERSIONS starts with ${first_supported:-nothing}, but bazel_compatibility with $minimum"
fi

exit "$status"
