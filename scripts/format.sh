#!/usr/bin/env bash
set -euo pipefail

case "$#:${1-}" in
    0:|1:--check) ;;
    1:-h|1:--help) printf 'Usage: %s [--check]\n' "$0"; exit 0 ;;
    *) printf 'Usage: %s [--check]\n' "$0" >&2; exit 2 ;;
esac

cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.."
if [[ ! -x ./out/slc ]]; then
    printf 'Build out/slc before running this script.\n' >&2
    exit 1
fi

# Leave test fixtures alone. Use one process per file to bound memory use.
git ls-files -z -- stack.stack stackls.stack 'lib/*.stack' 'examples/*.stack' |
    (
        status=0
        while IFS= read -r -d '' path; do
            ./out/slc fmt "$@" "$path" || status=1
        done
        exit "$status"
    )
