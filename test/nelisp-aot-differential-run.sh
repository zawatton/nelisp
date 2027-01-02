#!/bin/sh
# nelisp-aot-differential-run.sh DIR --- run the generated cases, one process each.
#
# DIR holds cases.el, count.txt and the .neln artifacts written by
# scripts/nelisp-aot-differential-cases.el.  Each case gets its own reader
# process, so a native fault costs one case and names it.
#
# JOBS          processes at a time (default: CPU count, at most 6)
# CASE_SECONDS  limit for one case (default 90; a case takes about 6 s with a plain reader, under 1 s with a baked one).
#               Broken native code often hangs instead of crashing: printing a
#               string with a garbage length never ends.
#
# A case fails on a wrong answer, a crash, a timeout, or when the compiler
# refuses it (then nothing was compared).  Prints GATE-COUNT; exit 1 on findings.
set -u
dir=${1:?usage: nelisp-aot-differential-run.sh DIR}
dir=$(cd "$dir" && pwd) || exit 2
root=$(cd "$(dirname "$0")/.." && pwd) || exit 2
bin=${NELISP_BIN:-$root/target/nelisp}
case "$bin" in /*) : ;; *) bin=$(pwd)/$bin ;; esac
CASE_SECONDS=${CASE_SECONDS:-90}

if [ "${2:-}" = --case ]; then
  k=$3; prelude=$dir/prelude-$k.el; out=$dir/case-$k.out
  cat > "$prelude" <<EOF
(load "$root/lisp/nelisp-native-load.el")
(load "$dir/cases.el")
(defvar nelisp-aot-differential-dir "$dir")
(defvar nelisp-aot-differential-chunk $k)
(defvar nelisp-aot-differential-chunk-size 1)
(load "$root/test/nelisp-aot-differential-driver.el")
EOF
  timeout -k 5 "$CASE_SECONDS" "$bin" --load "$prelude" > "$out" 2>&1 < /dev/null
  rc=$?
  summary=$(grep -a "^differential chunk $k:" "$out" | tail -n 1)
  name=$(grep -a '^RUN ' "$out" | tail -n 1 | cut -c5-)
  case "$rc:$summary" in
    0:*", 0 wrong, 0 not native") verdict=ok ;;
    124:*|137:*) verdict="TIMEOUT after ${CASE_SECONDS}s" ;;
    *", 0 wrong, "*" not native") verdict="NOT-NATIVE or exit $rc" ;;
    *" wrong, "*) verdict=WRONG ;;
    *) verdict="CRASH exit $rc" ;;
  esac
  echo "$RUN_ID $k ${name:-?} $verdict" > "$dir/case-$k.verdict"
  exit 0
fi

count=$(cat "$dir/count.txt") || exit 2
case "$count" in
  ''|*[!0-9]*|0) echo "[diff] no cases in $dir"; echo "GATE-COUNT checked=0 findings=1"; exit 1 ;;
esac
jobs=${JOBS:-$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 2)}
[ -n "${JOBS:-}" ] || [ "$jobs" -le 6 ] || jobs=6
# A verdict left by an earlier run carries another id and does not count.
RUN_ID=$(date +%s)-$$
export CASE_SECONDS RUN_ID NELISP_BIN="$bin"
echo "[diff] $count cases, $jobs at a time, limit ${CASE_SECONDS}s each"
seq 0 $((count - 1)) |
  xargs -P "$jobs" -I '{}' sh "$root/test/nelisp-aot-differential-run.sh" "$dir" --case '{}'

ran=0; bad=0; k=0
while [ "$k" -lt "$count" ]; do
  v=$(cat "$dir/case-$k.verdict" 2>/dev/null)
  case "$v" in
    "$RUN_ID $k "*) ran=$((ran + 1)); v=${v#"$RUN_ID "} ;;
    *) v="$k ? NO-VERDICT" ;;
  esac
  case "$v" in
    *" ok") : ;;
    *) bad=$((bad + 1)); echo "[diff] FAIL case $v"
       grep -a '^WRONG ' "$dir/case-$k.out" 2>/dev/null | head -n 2 | cut -c1-300 ;;
  esac
  k=$((k + 1))
done
echo "GATE-COUNT checked=$ran findings=$bad"
if [ "$bad" -eq 0 ]; then
  echo "aot-differential: PASS"
else
  echo "aot-differential: FAIL"
  exit 1
fi
