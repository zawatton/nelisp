#!/usr/bin/env bash
# Build every Windows output on the standalone runtime with no program in PATH.
# Repeat in another directory, time zone and umask, and compare with GNU Emacs.
set -euo pipefail
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
nelisp=${NELISP:-$root/target/nelisp}
work=$(mktemp -d "${TMPDIR:-/tmp}/binlib1-self.XXXXXX")
trap 'rm -rf "$work"' EXIT
mkdir "$work"/{one,two,gnu,home,empty}
form="(progn
  (binlib1-build-relocatable 'windows-x86_64 'object \"obj/arith.obj\")
  (binlib1-build-relocatable 'windows-x86_64 'static \"lib/arith.lib\")
  (binlib1-build-dll \"dll/arith.dll\")
  (binlib1-build-executable 'console \"console/program.exe\")
  (binlib1-build-executable 'gui \"gui/program.exe\" :manifest '(:dpi-aware t)))"
run() {
    local directory=$1 zone=$2 mask=$3
    shift 3
    (cd "$work/$directory" && umask "$mask" &&
         env -i PATH="$work/empty" HOME="$work/home" TMPDIR="$work/$directory" TZ="$zone" \
             LC_ALL=C.UTF-8 BINLIB1_FIXTURES="$here" \
             "$@" -L "$root/lisp" -L "$root/src" -l "$here/build.el" --eval "$form" \
             > log 2>&1) || { cat "$work/$directory/log" >&2; return 1; }
    rm "$work/$directory/log"
}
run one UTC 022 "$nelisp" --batch
run two Asia/Tokyo 077 "$nelisp" --batch
count=$(find "$work/one" -type f | wc -l)
test "$count" = 13
diff -r "$work/one" "$work/two"
if emacs=$(command -v "${EMACS:-emacs}"); then
    run gnu UTC 022 "$emacs" -Q --batch
    diff -r "$work/one" "$work/gnu"
    echo "PASS $count Windows files from the standalone runtime, reproducible and equal to GNU Emacs"
else
    echo "PASS $count Windows files from the standalone runtime, reproducible (GNU Emacs unavailable)"
fi
