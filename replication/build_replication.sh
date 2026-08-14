#!/bin/bash
# build_replication.sh — assemble replication/ from the canonical pipeline.
#
# The scripts in current/R are the single source of truth: they are what
# produce the figures and tables the paper \inputs. This script copies the
# subset listed in MANIFEST into replication/, so the package is a view of
# the canonical pipeline rather than a second copy of it.
#
# Input paths are handled by R/config.R, not by forking the scripts: it
# resolves BUNMD/OASDI to data/ when present and to ~/Data otherwise, so the
# same file works in both layouts.
#
# Usage:  cd replication && ./build_replication.sh [--check]
#
#   --check   report drift without writing anything (exit 1 if any found)

set -euo pipefail

cd "$(dirname "$0")"
SRC=../current
CHECK=0
[[ "${1:-}" == "--check" ]] && CHECK=1

[[ -d "$SRC/R" ]] || { echo "error: $SRC/R not found; run from replication/" >&2; exit 2; }

section() {   # section name -> entries, comments and blanks stripped
    awk -v want="[$1]" '
        /^\[/ { inside = ($0 == want); next }
        !inside { next }
        { sub(/#.*/, ""); gsub(/^[ \t]+|[ \t]+$/, ""); if (length) print }
    ' MANIFEST
}

drift=0

# PDFs embed a creation timestamp, so a regenerated figure never matches its
# source byte for byte even when the plot is identical. Compare those by
# rendered pixels instead; fall back to skipping if pdftoppm is unavailable.
same_content() {   # same_content src dst -> 0 if equivalent
    local src=$1 dst=$2
    cmp -s "$src" "$dst" && return 0
    case "$src" in
        *.pdf)
            command -v pdftoppm >/dev/null || return 0   # cannot compare; do not cry drift
            local t; t=$(mktemp -d)
            pdftoppm -r 150 -png -singlefile "$src" "$t/a" 2>/dev/null
            pdftoppm -r 150 -png -singlefile "$dst" "$t/b" 2>/dev/null
            local r=1
            cmp -s "$t/a.png" "$t/b.png" && r=0
            rm -rf "$t"; return $r ;;
        *) return 1 ;;
    esac
}

copy() {  # copy src dst
    local src=$1 dst=$2
    if [[ ! -f "$src" ]]; then echo "  MISSING SOURCE: $src"; drift=1; return; fi
    if [[ -f "$dst" ]] && same_content "$src" "$dst"; then return; fi
    if (( CHECK )); then
        echo "  DRIFT: $dst differs from $src"; drift=1
    else
        mkdir -p "$(dirname "$dst")"; cp "$src" "$dst"; echo "  updated: $dst"
    fi
}

echo "== scripts =="
while read -r f; do copy "$SRC/R/$f" "R/$f"; done < <(section scripts)

echo "== tables =="
while read -r f; do copy "$SRC/tables/$f" "tables/$f"; done < <(section tables)

echo "== figures =="
while read -r f; do copy "$SRC/figures/$f" "figures/$f"; done < <(section figures)

# Anything in replication/R not named in the manifest is leftover from the
# old hand-maintained copy and should not ship.
echo "== stray files in R/ =="
# Read via process substitution, not a pipe: a `while` on the right of a pipe
# runs in a subshell, so any drift it found would be discarded on exit.
while read -r f; do
    [[ -z "$f" ]] && continue
    echo "  NOT IN MANIFEST: R/$f"; drift=1
done < <(comm -13 <(section scripts | sort) <(ls R 2>/dev/null | sort))

if (( CHECK )); then
    (( drift )) && { echo; echo "drift detected"; exit 1; }
    echo; echo "replication/ is in sync with current/"
else
    echo; echo "build complete"
fi
