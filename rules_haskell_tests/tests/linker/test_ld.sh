#!/bin/sh
# A linker for the tests: links with the linker that the C compiler would run
# otherwise, and defines the symbol `rules_haskell_test_linker`. The test code
# references that symbol, so it only links, and loads in Template Haskell
# splices, if this linker is used.

if [ -n "$RULES_HASKELL_TEST_LD" ]; then
    echo "$0: called recursively" >&2
    exit 1
fi
export RULES_HASKELL_TEST_LD=1

# GCC finds this script through `-B`, under the name it asked for, e.g.
# `ld.bfd` for `-fuse-ld=bfd`. It passes its program search path, the `-B`
# directories included, in `COMPILER_PATH`: the next linker of that name, or
# else `ld`, in that path is the one it would run otherwise. Nixpkgs' compiler
# wrapper names the directory of its linker with `-B` too.
self=$(readlink -f "$0")
ld=
for name in "$(basename "$0")" ld; do
    old_ifs=$IFS
    IFS=:
    for dir in $COMPILER_PATH; do
        candidate="$dir/$name"
        if [ -x "$candidate" ] && [ "$(readlink -f "$candidate")" != "$self" ]; then
            ld=$candidate
            break
        fi
    done
    IFS=$old_ifs
    [ -n "$ld" ] && break
done

# Without such a linker in `COMPILER_PATH`, ask GCC for its default one.
if [ -z "$ld" ] && [ -n "$COLLECT_GCC" ]; then
    ld=$(env -u COMPILER_PATH "$COLLECT_GCC" -print-prog-name=ld)
fi
exec "${ld:-ld}" --defsym=rules_haskell_test_linker=42 "$@"
