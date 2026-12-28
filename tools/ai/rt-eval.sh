#!/bin/bash
# rt-eval.sh [-g] [-b BINARY] [-d DUMP] [-t SECONDS] [-l FILE.el]... FORM...: evaluate each FORM in a fresh runtime started
# from its dump and print "FORM => VALUE" or the error with its data.  -l loads changed definitions first (guards such as
# `unless (fboundp ...)' are removed around the definitions of FILE by loading them bare: put only the definition in FILE).
# -g also runs GNU Emacs ($EMACS, default emacs) and prints both answers only where they differ, then the count.
# Without -g, what the forms print and each value appear as the runtime writes them, so a run that is killed (after -t
# SECONDS, default 120, or from outside) shows how far it got.  Without -b the binary is the first one of the dump's tree
# and of this tree that accepts the dump.
set -uo pipefail; ulimit -v 8388608; R=$(cd "$(dirname "$0")/../.." && pwd); g=0 b= d=$R/build/nemacs-runtime.dump T=120 l=()
while getopts gb:d:l:t: o; do case $o in g) g=1;; b) b=$(readlink -f "$OPTARG");; d) d=$(readlink -f "$OPTARG");; l) l+=("$(readlink -f "$OPTARG")");; t) T=$OPTARG;; *) exit 2;; esac; done; shift $((OPTIND-1))
[ $# -gt 0 ] || { sed -n 2,7p "$0"; exit 2; }
t=$(mktemp -d); trap 'find "$t" -delete' EXIT; mkdir "$t/home"; f=$t/forms.el

# A runtime that rejects its dump says so on stderr, evaluates nothing and exits 0.
accepts(){ NELISP_HOME=$R LC_ALL=C.UTF-8 timeout 60 "$1" --cold-load-from "$d" --eval '(kill-emacs 0)' </dev/null >/dev/null 2>"$t/probe" && ! grep -q 'could not load dump file\|cold-load rejected' "$t/probe"; }
[ -f "$d" ] || { echo "rt-eval: no dump $d" >&2; exit 2; }
if [ -n "$b" ]; then
  accepts "$b" || { echo "rt-eval: $b does not accept $d" >&2; head -2 "$t/probe" | cut -c1-300 >&2; exit 2; }
else
  near=$(dirname "$(dirname "$d")")
  for c in "$near"/target/nelisp "$near"/target/nelisp-dynamic "$R"/target/nelisp "$R"/target/nelisp-dynamic; do
    [ -x "$c" ] && accepts "$c" && { b=$c; break; }
  done
  [ -n "$b" ] || { echo "rt-eval: no binary under $near/target or $R/target accepts $d" >&2; exit 2; }
fi

{ echo ';; -*- lexical-binding: t; -*-'; n=0; for x; do n=$((n+1)); printf '(let ((print-escape-newlines t)) (princ (format "\\001%d %%s\\n" (condition-case e (let ((print-length 60) (print-level 12)) (prin1-to-string (progn %s\n))) (error (format "ERROR %%S" e))))))\n' $n "$x"; done; } > "$f"
rl=""; for x in "${l[@]}"; do rl="$rl (load \"$x\" nil t t)"; done
run(){ (cd "$t" && LC_ALL=C.UTF-8 TZ=UTC HOME=$t/home exec timeout "$T" "$@" </dev/null); }
runtime(){ NELISP_HOME=$R run "$b" --cold-load-from "$d" --eval "(progn (nemacs-runtime-dump-reinit)$rl (load \"$f\" nil t t) (kill-emacs 0))"; }
failed(){ if [ "$1" = 124 ]; then echo "runtime: killed after ${T}s"; else echo "runtime: exit $1"; fi; }
# The line of a value starts after \001N; anything before it was printed by the form.
forms=("$@")
show(){
  local line before rest n
  while IFS= read -r line || [ -n "$line" ]; do
    if [[ $line == *$'\001'* ]]; then
      before=${line%%$'\001'*} rest=${line#*$'\001'} n=${rest%% *}
      [ -z "$before" ] || printf '%s\n' "$before"
      printf '%s => %s\n' "${forms[n-1]}" "${rest#* }"
    else
      printf '%s\n' "$line"
    fi
  done
}

if [ $g = 0 ]; then
  runtime | show; rc=${PIPESTATUS[0]}
  [ "$rc" = 0 ] || failed "$rc"
  exit "$rc"
fi
runtime > "$t/rt" 2>"$t/err"; rc=$?
[ $rc = 0 ] || { failed $rc; show < "$t/rt"; tail -3 "$t/err" | cut -c1-300; }
run "${EMACS:-emacs}" -Q --batch -l "$f" > "$t/gnu" 2>/dev/null; n=0 bad=0
value(){ sed -n "s/^.*$(printf '\001')$1 //p" "$2"; }
for x; do n=$((n+1)); a=$(value $n "$t/gnu"); c=$(value $n "$t/rt"); [ "$a" = "$c" ] || { bad=$((bad+1)); printf '%s\n  GNU     %s\n  runtime %s\n' "$x" "$a" "$c"; }; done
echo "rt-eval: $# forms, $bad differ"; [ $bad = 0 ]
