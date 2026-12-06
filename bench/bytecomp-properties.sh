#!/bin/sh
# Capture the full compiler property inventory and compare the two images.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
gnu=${EMACS:-emacs-31.1}
nelisp=${NELISP:-"$root/target/nelisp-dynamic"}
dump=${NEMACS_RUNTIME_DUMP:-"$root/build/nemacs-runtime.dump"}
run=$(mktemp -d "$root/build/bytecomp-properties.XXXXXXXX")
mkdir "$run/home" "$run/tmp" "$run/cwd"
export LC_ALL=C HOME="$run/home" TMPDIR="$run/tmp"
export NELISP_HOME="$root" NELISP_GNU_LISP="$root/vendor/emacs-lisp"
cd "$run/cwd"
"$gnu" -Q --batch -l "$root/bench/bytecomp-properties.el" >"$run/gnu-raw.tsv"
"$nelisp" --cold-load-from "$dump" --eval \
    "(progn (nemacs-runtime-dump-reinit) (load \"$root/bench/bytecomp-properties.el\" nil t t t) (kill-emacs 0))" >"$run/nelisp-raw.tsv"
for engine in gnu nelisp; do
    sort "$run/$engine-raw.tsv" >"$run/$engine.tsv"
    cut -f1-2 "$run/$engine.tsv" | sort -u >"$run/$engine-keys.tsv"
done
comm -23 "$run/gnu-keys.tsv" "$run/nelisp-keys.tsv" >"$run/gnu-only.tsv"
comm -13 "$run/gnu-keys.tsv" "$run/nelisp-keys.tsv" >"$run/nelisp-only.tsv"
diff -u "$run/gnu.tsv" "$run/nelisp.tsv" >"$run/values.diff" || test "$?" -eq 1
printf '%s\n' "$run"
