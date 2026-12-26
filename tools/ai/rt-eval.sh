#!/bin/bash
# rt-eval.sh [-g] [-b BINARY] [-d DUMP] [-l FILE.el]... FORM...: evaluate each FORM in a fresh runtime started from its dump and
# print "FORM => VALUE" or the error with its data.  -l loads changed definitions first (guards such as `unless (fboundp ...)' are
# removed around the definitions of FILE by loading them bare: put only the definition in FILE).  -g also runs GNU Emacs
# ($EMACS, default emacs) and prints both answers only where they differ, then the count.
set -uo pipefail; ulimit -v 8388608; R=$(cd "$(dirname "$0")/../.." && pwd); g=0 b=$R/target/nelisp d=$R/build/nemacs-runtime.dump l=()
while getopts gb:d:l: o; do case $o in g) g=1;; b) b=$(readlink -f "$OPTARG");; d) d=$(readlink -f "$OPTARG");; l) l+=("$(readlink -f "$OPTARG")");; *) exit 2;; esac; done; shift $((OPTIND-1))
[ $# -gt 0 ] || { sed -n 2,5p "$0"; exit 2; }
t=$(mktemp -d); trap 'find "$t" -delete' EXIT; mkdir "$t/home"; f=$t/forms.el
{ echo ';; -*- lexical-binding: t; -*-'; n=0; for x; do n=$((n+1)); printf '(princ (format "%d %%s\\n" (condition-case e (let ((print-escape-newlines t) (print-length 60) (print-level 12)) (prin1-to-string (progn %s\n))) (error (format "ERROR %%S" e)))))\n' $n "$x"; done; } > "$f"
rl=""; for x in "${l[@]}"; do rl="$rl (load \"$x\" nil t t)"; done
run(){ (cd "$t" && LC_ALL=C.UTF-8 TZ=UTC HOME=$t/home timeout 120 "$@" </dev/null 2>"$t/err"); }
NELISP_HOME=$R run "$b" --cold-load-from "$d" --eval "(progn (nemacs-runtime-dump-reinit)$rl (load \"$f\" nil t t) (kill-emacs 0))" > "$t/rt"; rc=$?
[ $rc = 0 ] || { echo "runtime: exit $rc"; tail -3 "$t/err" | cut -c1-300; }
if [ $g = 0 ]; then n=0; for x; do n=$((n+1)); echo "$x => $(sed -n "s/^$n //p" "$t/rt")"; done; exit $rc; fi
run "${EMACS:-emacs}" -Q --batch -l "$f" > "$t/gnu"; n=0 bad=0
for x; do n=$((n+1)); a=$(sed -n "s/^$n //p" "$t/gnu"); c=$(sed -n "s/^$n //p" "$t/rt"); [ "$a" = "$c" ] || { bad=$((bad+1)); printf '%s\n  GNU     %s\n  runtime %s\n' "$x" "$a" "$c"; }; done
echo "rt-eval: $# forms, $bad differ"; [ $bad = 0 ]
