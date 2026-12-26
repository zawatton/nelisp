#!/usr/bin/env bash
# Dynamic modules (GNU emacs-module.c) against real C modules.
#
#   tools/emacs-module-smoke.sh [EMACS]
#
# EMACS is an Emacs command line, by default bin/nemacs of this tree; give
# `emacs' to run GNU.  Set WRITE_GNU=1 to record what EMACS prints for
# test/emacs-module-probe.el in test/emacs-module-probe.gnu.
#
# 1. GNU 31.1's test/src/emacs-module-tests.el with its mod-test.c, both
#    unchanged (test/emacs-lib/fixtures/emacs-module/).
# 2. test/emacs-module-probe.el, compared with GNU's output.
#
# The C files are test input: the runtime has no C.  Without a C compiler or
# gmp.h there is nothing to load, and the script says so and exits with 77.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
fixtures="$root/test/emacs-lib/fixtures/emacs-module"
emacs="${1:-$root/bin/nemacs}"
emacs="$(command -v "$emacs")" || { echo "emacs-module-smoke: no Emacs: $1" >&2; exit 2; }
export LC_ALL=C.UTF-8 TZ=UTC

skip() {
  echo "******************************************************************" >&2
  echo "SKIPPED emacs-module-smoke: $1" >&2
  echo "SKIPPED emacs-module-smoke: dynamic modules were NOT tested" >&2
  echo "******************************************************************" >&2
  exit 77
}
cc="${CC:-gcc}"
command -v "$cc" > /dev/null || skip "no C compiler ($cc)"
work="$(mktemp -d "${TMPDIR:-/tmp}/emacs-module-smoke.XXXXXX")" || exit 2
trap 'rm -rf "$work"' EXIT
echo '#include <gmp.h>' > "$work/gmp.c"
"$cc" -c -o "$work/gmp.o" "$work/gmp.c" 2> /dev/null || skip "no gmp.h (mod-test.c needs it)"

# The tests look for ../test/src/... from `invocation-directory', and start
# that directory's `invocation-name' again.
modules="$work/test/src/emacs-module-resources"
mkdir -p "$modules" "$work/src" "$work/include"
printf '#!/bin/sh\nexec "%s" "$@"\n' "$emacs" > "$work/src/emacs"
chmod +x "$work/src/emacs"
echo '#define _GNU_SOURCE 1' > "$work/include/config.h"
cp "$fixtures/emacs-module.h" "$work/include/"
cp "$fixtures/mod-test.c" "$fixtures/probe.c" "$modules/"
cp "$fixtures/emacs-module-tests.el" "$work/test/src/"
for module in mod-test probe; do
  "$cc" -shared -fPIC -I"$work/include" -o "$modules/$module.so" \
        "$modules/$module.c" -lgmp || { echo "emacs-module-smoke: $module.c does not compile" >&2; exit 1; }
done

run() { timeout "${SMOKE_TIMEOUT:-300}" "$emacs" -batch -Q --eval \
  "(setq invocation-name \"emacs\" invocation-directory \"$work/src/\"
         emacs-module-probe-file \"$modules/probe.so\")" "$@"; }

run -l "$root/test/emacs-module-probe.el" > "$work/probe.out" 2> "$work/probe.err" &
probe=$!
run -l ert -l "$work/test/src/emacs-module-tests.el" \
    -f ert-run-tests-batch-and-exit > "$work/ert.log" 2>&1
ert=$?
wait "$probe"; probe=$?
# File names of the work directory differ from run to run.
sed "s|$work|WORK|g" "$work/probe.out" > "$work/probe.txt"

status=0
if [ "$ert" -ne 0 ]; then
  status=1; tail -n 150 "$work/ert.log"
else
  grep -a -E '^Ran |SKIPPED' "$work/ert.log"
fi
if [ "${WRITE_GNU:-0}" = 1 ]; then
  cp "$work/probe.txt" "$root/test/emacs-module-probe.gnu"
elif [ "$probe" -ne 0 ] ||
     ! diff -a "$root/test/emacs-module-probe.gnu" "$work/probe.txt"; then
  status=1; tail -n 5 "$work/probe.err"
fi
[ "$status" = 0 ] && echo "emacs-module-smoke: PASS" || echo "emacs-module-smoke: FAIL (ert $ert, probe $probe)"
exit "$status"
