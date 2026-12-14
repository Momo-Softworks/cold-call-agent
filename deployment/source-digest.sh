#!/bin/sh
# Print the deterministic digest of the packageable runtime source snapshot.
set -eu

if [ "$#" -gt 1 ]; then
    printf 'usage: %s [PROJECT_ROOT]\n' "$0" >&2
    exit 2
fi

if [ "$#" -eq 1 ]; then
    root=$1
else
    root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
fi

for path in guix.scm src/scheme-common src/guile; do
    if [ ! -e "$root/$path" ]; then
        printf 'source-digest: missing required path: %s\n' "$path" >&2
        exit 1
    fi
done

(
    CDPATH= cd -- "$root"
    find guix.scm src/scheme-common src/guile -type f -print0 \
        | LC_ALL=C sort -z \
        | xargs -0 sha256sum \
        | sha256sum \
        | cut -d ' ' -f 1
)
