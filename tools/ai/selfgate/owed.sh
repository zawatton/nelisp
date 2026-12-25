#!/bin/bash
# owed.sh OUTDIR: host ERT files that no other gate check runs.  Run from the
# repository root; logs go to OUTDIR.  Prints one receipt line,
# "ok owed (N tests)" or "FAIL owed: NAMES", and exits 0 or 1.
# The jobs run in parallel on SELFGATE_CPUS with $EMACS.
set -u
ulimit -v 8388608 || exit 2
out=${1:?usage: owed.sh OUTDIR}
mkdir -p "$out/home"
cpus=${SELFGATE_CPUS:-0-3}
emacs=${EMACS:-$(command -v emacs-31.1 || command -v emacs)}

# JOB|FILE|SELECTOR.  The last two files load the directcall tests, which run
# once, in their own job.  The standalone-target file is split around its two
# slowest tests; "st-rest" is the exact complement of the other two jobs.
slow1=nelisp-standalone-target-macos-procargs-env-is-bounded
slow2=nelisp-standalone-target-midform-gc-default-boot-state
jobs=(
  "directcall|nelisp-directcall-test|t"
  "gap-buffer-leaf|nelisp-gap-buffer-leaf-test|(quote (not \"^ndc-\"))"
  "subr-object|nelisp-subr-object-test|(quote (not \"^ndc-\"))"
  "cachekey|nelisp-standalone-cachekey-test|t"
  "st-procargs|nelisp-standalone-target-test|(quote (member $slow1))"
  "st-midform|nelisp-standalone-target-test|(quote (member $slow2))"
  "st-rest|nelisp-standalone-target-test|(quote (not (member $slow1 $slow2)))"
)
pids=()
for j in "${jobs[@]}"; do
  IFS='|' read -r name file selector <<< "$j"
  HOME=$out/home timeout 900 taskset -c "$cpus" "$emacs" -Q --batch \
    -L lisp -L src -L scripts -L test -L packages/emacs-lib-core/src \
    -l "test/$file.el" --eval "(ert-run-tests-batch-and-exit $selector)" \
    > "$out/$name.log" 2>&1 &
  pids+=($!)
done

total=0; skipped=0; bad=()
for i in "${!jobs[@]}"; do
  name=${jobs[$i]%%|*}
  wait "${pids[$i]}"; rc=$?
  ran=$(grep -aE '^(Aborted: )?Ran [0-9]+ tests?,' "$out/$name.log" | tail -1)
  n=$(sed -n 's/.*Ran \([0-9]*\) tests\{0,1\},.*/\1/p' <<< "$ran")
  k=$(grep -oE '[0-9]+ skipped' <<< "$ran" | grep -oE '^[0-9]+')
  total=$((total + ${n:-0})); skipped=$((skipped + ${k:-0}))
  failed=$(grep -aE '^ +FAILED +[^ 0-9]' "$out/$name.log" | awk '{print $2}')
  if [ -z "$n" ]; then bad+=("$name(no-result,exit=$rc)")
  elif [ "$n" -eq 0 ]; then bad+=("$name(zero-tests)")
  elif [ -n "$failed" ]; then bad+=($failed)
  elif [ "$rc" -ne 0 ]; then bad+=("$name(exit=$rc)")
  fi
done

if [ "${#bad[@]}" -ne 0 ]; then
  echo "FAIL owed: ${bad[*]}"
  exit 1
fi
note="$total tests"
[ "$skipped" -eq 0 ] || note="$note, $skipped skipped"
echo "ok owed ($note)"
