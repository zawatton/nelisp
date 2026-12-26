#!/bin/bash
# rows-vs-base.sh [-j JOBS] [-b BINARY] [-d DUMP] [-B BASEBINARY] [-D BASEDUMP] [-R BASEROOT] [-o DIR] [ROW...]
# Run the comparison rows (every one that is not excluded, or ROW...) on the tree's runtime and on a base runtime, all in
# one pool of JOBS runners, and print only the rows whose state differs: "ROW base=STATE tree=STATE".  A state is pass,
# fail (output differs from GNU) or error (no complete result).  A row that differs is run again alone on both sides, so
# that a failure from load does not show.  Both sides run the tree's test files.
# Defaults: target/nelisp-dynamic with build/nemacs-runtime.dump against build/base/ (build-and-check.py --save-base);
# BASEROOT, the source tree the base runtime belongs to, is this tree.
# Exit status: 0 no difference, 1 differences, 2 wrong use or nothing to run.
set -uo pipefail
ulimit -v 8388608
R=$(cd "$(dirname "$0")/../.." && pwd)
RUNNER=${ROWS_RUNNER:-$R/tools/ai/selfgate/run-par-dump-rows.py}
jobs=$(nproc) bin=$R/target/nelisp-dynamic dump=$R/build/nemacs-runtime.dump
bbin=$R/build/base/nelisp bdump=$R/build/base/nemacs-runtime.dump broot=$R out=
while getopts j:b:d:B:D:R:o: o; do
  case $o in
    j) jobs=$OPTARG ;; b) bin=$(readlink -f "$OPTARG") ;; d) dump=$(readlink -f "$OPTARG") ;;
    B) bbin=$(readlink -f "$OPTARG") ;; D) bdump=$(readlink -f "$OPTARG") ;; R) broot=$(readlink -f "$OPTARG") ;;
    o) out=$OPTARG ;; *) exit 2 ;;
  esac
done
shift $((OPTIND - 1))
for f in "$bin" "$dump" "$bbin" "$bdump"; do
  [ -e "$f" ] || { echo "rows-vs-base: no file $f" >&2; exit 2; }
done
out=${out:-$R/build/rows-vs-base}
mkdir -p "$out/state"
out=$(cd "$out" && pwd)
find "$out/state" -type f -delete

if [ $# -gt 0 ]; then
  rows=("$@")
else
  excluded=" $(python3 "$RUNNER" --root "$R" --list-excluded | tr '\n' ' ') "
  rows=()
  for f in "$R"/test/par-*.el; do
    row=$(basename "$f" .el)
    [[ $excluded == *" $row "* ]] || rows+=("$row")
  done
fi
[ ${#rows[@]} -gt 0 ] || { echo "rows-vs-base: no rows" >&2; exit 2; }

# one SIDE ROW: write the state of ROW on SIDE into $out/state/SIDE.ROW
one() {
  local side=$1 row=$2 root=$R binary=$bin image=$dump line state
  [ "$side" = base ] && { root=$broot binary=$bbin image=$bdump; }
  line=$(python3 "$RUNNER" --tag "$side-$row" --root "$root" --tests-root "$R" --binary "$binary" --dump "$image" \
           --row "$row" --evidence "$out/evidence" 2>&1 | grep -m1 "^$row: ")
  case $line in
    *"exit=0 complete=True"*"match=True"*) state=pass ;;
    *"complete=True"*"match=False"*) state=fail ;;
    *) state=error ;;
  esac
  printf '%s\n' "$state" > "$out/state/$side.$row"
}
export -f one
export R RUNNER bin dump bbin bdump broot out

for row in "${rows[@]}"; do printf 'tree %s\nbase %s\n' "$row" "$row"; done |
  xargs -P "$jobs" -n 2 bash -c 'one "$0" "$1"'

state() { cat "$out/state/$1.$2" 2>/dev/null || echo error; }
differ=0
for row in "${rows[@]}"; do
  [ "$(state base "$row")" = "$(state tree "$row")" ] && continue
  one tree "$row"
  one base "$row"
  b=$(state base "$row") t=$(state tree "$row")
  [ "$b" = "$t" ] && continue
  echo "$row base=$b tree=$t"
  differ=$((differ + 1))
done
echo "rows-vs-base: ${#rows[@]} rows, $differ differ"
[ $differ = 0 ]
