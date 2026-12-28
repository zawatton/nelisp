#!/bin/bash
# Test of rt-prof.sh on the built runtime (arguments go to rt-prof.sh, e.g. -d DUMP): the slow callee heads the list, its
# time counts in the caller's total and not in the caller's self time, and the functions are put back.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd)
t=$(mktemp -d)
trap 'find "$t" -delete' EXIT
cat > "$t/f.el" <<'E'
(defun ptest/slow () (let ((i 0)) (while (< i 3000) (setq i (1+ i)))))
(defun ptest/caller () (ptest/slow) (ptest/slow))
(defvar ptest/before (symbol-function 'ptest/slow))
E
out=$("$here/rt-prof.sh" "$@" -c 3 -n 5 -l "$t/f.el" '(ptest/caller)' 2>&1)
rc=$?
if [ $rc = 0 ] && echo "$out" | awk '
     $4 == "ptest/slow"   { s = NR; sc = $3; ss = $1 }
     $4 == "ptest/caller" { c = NR; cs = $1; ct = $2 }
     END { exit !(s && c && s < c && sc == 2.0 && cs < ss && ct >= ss) }'; then
  back=$("$here/rt-eval.sh" "$@" -l "$here/rt-prof.el" -l "$t/f.el" \
    '(progn (rt-prof (function ptest/caller) 1 0) (eq (symbol-function (quote ptest/slow)) ptest/before))' 2>&1 | tail -1)
  [[ $back == *'=> t' ]] || { echo "rt-prof-test: FAIL (not put back): $back"; exit 1; }
  echo "rt-prof-test: PASS"; exit 0
fi
echo "rt-prof-test: FAIL (exit $rc)"; echo "$out"; exit 1
