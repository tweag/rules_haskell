#!/bin/sh

set -eu

usage() {
	cat <<'EOF'
Usage: scripts/repin.sh [-i|--interactive]

Interactively repin selected "*-unpinned" Stackage repositories.

The script:
  1. Reads supported GHC versions from .github/workflows/workflow.yaml (test job matrix).
  2. Asks which GHC version to use.
  3. Lists discovered *-unpinned repositories and asks which to repin (or all).
  4. Runs `bazel run` for the selected `@<repo>//:pin` targets.

Options:
  -i, --interactive  Prompt for GHC version even if GHC_VERSION is already set.
  -h, --help         Show this help.

Environment:
  GHC_VERSION  Preselected GHC version. Skips the GHC prompt unless --interactive is used.
EOF
}

interactive=0
while [ $# -gt 0 ]; do
	case "$1" in
	-i | --interactive)
		interactive=1
		shift
		;;
	-h | --help)
		usage
		exit 0
		;;
	--)
		shift
		break
		;;
	-*)
		echo "Error: unknown option '$1'" >&2
		usage >&2
		exit 1
		;;
	*)
		echo "Error: unexpected argument '$1'" >&2
		usage >&2
		exit 1
		;;
	esac
done

script_dir=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
repo_root=$(CDPATH='' cd -- "$script_dir/.." && pwd)

workflow_file="$repo_root/.github/workflows/workflow.yaml"
if [ ! -f "$workflow_file" ]; then
	echo "Error: $workflow_file not found (run from the rules_haskell repository)." >&2
	exit 1
fi

selected_ghc=${GHC_VERSION:-}
if [ -n "$selected_ghc" ] && [ "$interactive" -eq 0 ]; then
	echo "Using GHC version from GHC_VERSION: $selected_ghc"
else
	if [ ! -t 0 ]; then
		echo "Error: no TTY available for GHC version selection. Set GHC_VERSION or run interactively." >&2
		exit 1
	fi

	if ! command -v yq >/dev/null 2>&1; then
		echo "Error: yq (Mike Farah's yq) is required but not found in PATH." >&2
		exit 1
	fi

	ghc_versions=$(yq -r '.jobs.test.strategy.matrix.ghc[]' "$workflow_file")

	if [ -z "$ghc_versions" ]; then
		echo "Error: could not determine GHC versions from $workflow_file." >&2
		exit 1
	fi

	if [ -n "$selected_ghc" ]; then
		echo "GHC_VERSION is set to '$selected_ghc' (ignored due to --interactive)."
	fi
	echo "Supported GHC versions (from $workflow_file):"
	i=1
	echo "$ghc_versions" | while IFS= read -r v; do
		[ -n "$v" ] || continue
		printf '  %d) %s\n' "$i" "$v"
		i=$((i + 1))
	done

	printf 'Select GHC version (number or version): '
	IFS= read -r choice || choice=
	choice=$(printf '%s' "$choice" | tr -d '[:space:]')

	if [ -z "$choice" ]; then
		echo "Error: no GHC version selected." >&2
		exit 1
	fi

	case "$choice" in
	*[!0-9.]*)
		echo "Error: invalid selection '$choice'." >&2
		exit 1
		;;
	esac

	if printf '%s' "$choice" | grep -q '^[0-9][0-9]*$'; then
		selected_ghc=$(echo "$ghc_versions" | sed -n "${choice}p")
	else
		# Allow typing the version directly.
		selected_ghc=$(echo "$ghc_versions" | grep -Fx "$choice" || true)
	fi

	if [ -z "$selected_ghc" ]; then
		echo "Error: invalid GHC version selection '$choice'." >&2
		exit 1
	fi
fi

export GHC_VERSION="$selected_ghc"
echo
echo "Using GHC_VERSION=$GHC_VERSION"
echo

# Find all "*-unpinned" repositories that have a non-empty "stack_snapshot_json" attribute.
unpinned=$(
	bazel query 'attr("stack_snapshot_json", "..*", filter("-unpinned$", //external:*))' |
		sed 's#^//external:##' |
		sed '/^$/d'
)

if [ -z "$unpinned" ]; then
	echo "No *-unpinned repositories with a stack_snapshot_json attribute were found."
	exit 0
fi

echo "Found repositories:"
i=1
echo "$unpinned" | while IFS= read -r repo; do
	[ -n "$repo" ] || continue
	printf '  %d) %s\n' "$i" "${repo%-unpinned}"
	i=$((i + 1))
done
echo "  a) all"
echo

if [ ! -t 0 ]; then
	echo "Error: no TTY available for repository selection. Run interactively." >&2
	exit 1
fi

printf "Select repositories to repin (e.g. 'a', '1 3', or '1,3'): "
IFS= read -r selection || selection=
selection=$(printf '%s' "$selection" | tr ',' ' ' | tr -s '[:space:]' ' ' | sed 's/^ //; s/ $//')

if [ -z "$selection" ]; then
	echo "No selection made. Nothing to do."
	exit 0
fi

selected_repos=""
case "$selection" in
a | A | all | ALL)
	selected_repos=$unpinned
	;;
*)
	for token in $selection; do
		case "$token" in
		*[!0-9]*)
			echo "Error: invalid selection '$token'. Use 'a' or numeric indices." >&2
			exit 1
			;;
		esac
		repo=$(echo "$unpinned" | sed -n "${token}p")
		if [ -z "$repo" ]; then
			echo "Error: selection '$token' is out of range." >&2
			exit 1
		fi
		# Deduplicate while preserving order.
		if ! printf '%s\n' "$selected_repos" | grep -Fxq "$repo"; then
			if [ -z "$selected_repos" ]; then
				selected_repos=$repo
			else
				selected_repos=$(printf '%s\n%s' "$selected_repos" "$repo")
			fi
		fi
	done
	;;
esac

if [ -z "$selected_repos" ]; then
	echo "No repositories selected. Nothing to do."
	exit 0
fi

count=$(printf '%s\n' "$selected_repos" | sed '/^$/d' | wc -l | tr -d ' ')
echo
echo "Repinning $count repository(ies) with GHC_VERSION=$GHC_VERSION:"
echo "$selected_repos" | while IFS= read -r repo; do
	[ -n "$repo" ] || continue
	printf '  - %s\n' "$repo"
done
echo

echo "$selected_repos" | while IFS= read -r repo; do
	[ -n "$repo" ] || continue
	pin_target="@${repo}//:pin"
	printf 'Running "%s"\n\n\n' "$pin_target"
	bazel run "$pin_target"
done
