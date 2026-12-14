#!/usr/bin/env bash
# Prints the Bazel versions that `.bcr/presubmit.yml` tests, one per line: the
# items of the `bazel:` list of its `matrix`.
#
# Usage: bcr_bazel_versions.sh <path to .bcr/presubmit.yml>
set -euo pipefail

awk '
  /^  bazel:/ { in_list = 1; next }
  in_list && /^ *#/ { next }
  in_list && /^  - / { print $2; next }
  in_list { exit }
' "$1"
