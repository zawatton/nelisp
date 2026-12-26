#!/bin/bash
# rt-prof.sh [-c COUNT] [-n TOP] [-b BINARY] [-d DUMP] [-t SECONDS] [-l FILE.el]... FORM: run FORM in the runtime COUNT times
# (default 20, after one run that is not counted) and print the TOP (default 25) Lisp functions by self time: milliseconds in
# the function itself and its primitives, milliseconds including callees, and calls, all per run of FORM.  The other options
# are those of rt-eval.sh.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd) c=20 n=25 o=()
while getopts c:n:b:d:t:l: f; do case $f in c) c=$OPTARG;; n) n=$OPTARG;; b|d|t|l) o+=("-$f" "$OPTARG");; *) exit 2;; esac; done
shift $((OPTIND-1))
[ $# = 1 ] || { sed -n 2,5p "$0"; exit 2; }
"$here/rt-eval.sh" ${o[@]+"${o[@]}"} -l "$here/rt-prof.el" "(rt-prof (lambda () $1) $c $n)" | sed '$d'
exit "${PIPESTATUS[0]}"
