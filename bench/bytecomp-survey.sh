#!/bin/sh
# Compare artifacts from NeLisp's baked runtime and GNU 31.1.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
export NELISP_HOME="$root" NELISP_GNU_LISP="$root/vendor/emacs-lisp"
export BYTECOMP_PACKAGES="$root/build/bytecomp-packages"
gnu=${EMACS:-emacs-31.1}
nelisp=${NELISP:-"$root/target/nelisp-dynamic"}
dump=${NEMACS_RUNTIME_DUMP:-"$root/build/nemacs-runtime.dump"}
"$root/bench/bytecomp-packages-fetch.sh" "$BYTECOMP_PACKAGES" >/dev/null
run=$(mktemp -d "$root/build/bytecomp-survey.XXXXXXXX")
mkdir "$run/gnu" "$run/nelisp" "$run/cwd" "$run/home" "$run/tmp"
export HOME="$run/home" TMPDIR="$run/tmp"
cd "$run/cwd"
BYTECOMP_OUTPUT="$run/gnu" "$gnu" -Q --batch -l "$root/bench/bytecomp-survey.el" >"$run/gnu.log"
BYTECOMP_OUTPUT="$run/nelisp" "$nelisp" --cold-load-from "$dump" --eval \
    "(progn (nemacs-runtime-dump-reinit) (load \"$root/bench/bytecomp-survey.el\" nil t t t) (kill-emacs 0))" >"$run/nelisp.log"
diff -u "$run/gnu.log" "$run/nelisp.log"
test "$(grep -c '^t ' "$run/gnu.log")" -eq 32
test "$(grep -c '^no-byte-compile ' "$run/gnu.log")" -eq 2
for engine in gnu nelisp; do
    set -- "$run/$engine/"*.elc
    test "$#" -eq 32
done
fail=0
for file in "$run/gnu/"*.elc; do
    if ! cmp -s "$file" "$run/nelisp/${file##*/}"; then
        printf 'Different artifact %s\n' "${file##*/}"
        fail=$((fail + 1))
    fi
done
printf '%s/32 byte-identical artifacts (%s)\n' "$((32 - fail))" "$run"
test "$fail" -eq 0
