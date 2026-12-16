#!/usr/bin/env bash
# Reproduce the gate's complete Ir part, without the unrelated parity/build gates.
# Usage: SELFGATE_CPUS=12 SELFGATE_DDSKK=... measure-ir.sh [repeat-count] [ROW...]
# stdout: repeat, row, iterations, stored baseline, measured Ir/call, seconds,
#         control instructions, measured instructions (retain precision for spreads).
# stderr: fixture/scaling results and total/iteration wall times.
set -euo pipefail
cd "$(dirname "$0")/../../.."
export LC_ALL=C
repeats=${1:-3}
if [ "$#" -gt 0 ]; then shift; fi
selected="$*"
for wanted in "$@"; do
  awk -F '\t' -v row="$wanted" '$1==row {found=1} END {exit !found}' tools/ai/selfgate/ir-baseline.tsv || {
    echo "measure-ir: unknown row $wanted" >&2; exit 2;
  }
done
[[ $repeats =~ ^[1-9][0-9]*$ ]] || exit 2
cpus=${SELFGATE_CPUS:-0-3}
taskset -pc "${cpus%%[,-]*}" "$BASHPID" >/dev/null
emacs=${SELFGATE_EMACS:-$(command -v emacs-31.1 || command -v emacs)}
[ -x target/nelisp ] && [ -s build/nemacs-runtime.dump ] || {
  echo "measure-ir: provide the pinned runtime binary and dump first" >&2; exit 2;
}
# A source fallback made gelc 5.5x larger without any runtime change. Baseline
# refresh must not silently accept an incomplete pinned artifact set.
if grep -q $'^gelc\t' tools/ai/selfgate/ir-baseline.tsv; then
  gui=${NELISP_HOME:-$PWD}/packages/nelisp-gui-xcb/src/nelisp-gui-pango.el
  [ -s "${gui}c" ] && [ ! "$gui" -nt "${gui}c" ] || {
    echo "measure-ir: gelc requires the pin's GUI .elc sidecars with fresh mtimes" >&2; exit 2;
  }
fi
mkdir -p .lane-tmp
work=$(mktemp -d "$PWD/.lane-tmp/selfgate.XXXXXX")
export TMPDIR=$work
cleanup() {
  if [ "${SELFGATE_IR_KEEP_WORK:-0}" = 1 ]; then
    echo "work: $work" >&2
  else
    rm -rf "$work"
  fi
}
trap cleanup EXIT
ulimit -v 8388608
fail() { echo "FAIL $*" >&2; exit 1; }
note() { echo "$*" >&2; }
printf '(selfgate-run)\n' > "$work/ir-window.el"
# Keep fixture selection, completion checks, custom rows and policy dispatch in
# one authority, exactly as the external intake refresh scripts do.
eval "$(sed -n '/^ir_window() {/,/^}/p; /^ir_once() {/,/^}/p' tools/ai/lane-selfgate.sh)"
start=$SECONDS
eval "$(awk '/^ir_once\(\) \{/{f=1} f&&/^export SELFGATE_/{g=1} g&&/^irtab=/{exit} g' tools/ai/lane-selfgate.sh)"
fixture_seconds=$((SECONDS-start))
printf '# repeat\trow\titerations\told\tmeasured\tseconds\ta\tb\n'
for ((repeat=1; repeat<=repeats; repeat++)); do
  begin=$SECONDS
  while IFS=$'\t' read -r row n baseline policy; do
    case "$row" in ''|'#'*) continue;; esac
    [ -n "$selected" ] && [[ " $selected " != *" $row "* ]] && continue
    row_start=$SECONDS
    if [ "$policy" = window ]; then a=0; else a=$(ir_once "$row" 0 "$policy"); fi
    b=$(ir_once "$row" "$n" "$policy")
    [ -n "$a" ] && [ -n "$b" ] || fail "ir: $row did not run"
    per=$(((b-a)/n))
    [ "$per" -gt 0 ] || fail "ir: $row did not measure positive instructions"
    printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$repeat" "$row" "$n" "$baseline" "$per" "$((SECONDS-row_start))" "$a" "$b"
  done < tools/ai/selfgate/ir-baseline.tsv
  echo "ir-wall repeat=$repeat seconds=$((SECONDS-begin)) fixtures=$fixture_seconds" >&2
done
echo "ir-total seconds=$((SECONDS-start))" >&2
