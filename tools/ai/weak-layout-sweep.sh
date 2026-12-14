#!/usr/bin/env bash
# Opt-in only: sweep one par weak-marker row across stack/environment/path layouts.
set -euo pipefail

if (($# < 1 || $# > 2)); then
  echo "usage: $0 BIN_ROOT [N]" >&2
  exit 2
fi
ROOT=$(cd "$1" && pwd)
N=${2:-100}
[[ $N =~ ^[0-9]+$ ]] && ((N > 0)) || { echo 'N must be positive' >&2; exit 2; }
S=/home/madblack-21/.cache/tmp/claude-1000/-home-madblack-21-Cowork-Notes/7d29a686-196f-41af-a494-f3000ca4a961/scratchpad
RUNNER="$S/cx/wsweep1/tools/ai/selfgate/run-par-dump-rows.py"
BIN="$ROOT/target/nelisp"
DUMP="$ROOT/build/nemacs-runtime.dump"
[[ -x $BIN && -s $DUMP ]] || { echo "missing build products in $ROOT" >&2; exit 2; }
OUT=${WEAK_LAYOUT_OUT:-"$ROOT/target/ai/weak-layout-sweep"}
ROW="$OUT/only-row"
mkdir -p "$ROW/test"
cp "$S/cx/wsweep1/test/par-buffer-marker-lifetime.el" "$ROW/test/"
cp "$S/cx/wsweep1/test/par-buffer-marker-lifetime.gnu" "$ROW/test/"
FAIL=0
PASS=0
RUNS=0

for ((i=0; i<N; i++)); do
  RUNS=$((RUNS+1))
  # Include both endpoints, then permute odd and even lengths throughout the range.
  if ((i == 0)); then PAD=0
  elif ((i == 1)); then PAD=4096
  else PAD=$(((i * 137) % 4097)); fi
  EVID="$OUT/evidence"
  DEPTH=$((i % 5))
  for ((d=0; d<DEPTH; d++)); do EVID="$EVID/d$((i % 7))"; done
  # Also vary the leaf path length independently from depth.
  EXTRA=$(((i * 31) % 181))
  EVID="$EVID/$(printf '%*s' "$EXTRA" '' | tr ' ' x)"
  mkdir -p "$EVID"
  TAG="layout-$i"
  PADVAL=$(head -c "$PAD" /dev/zero | tr '\0' p)
  CLEAN=$((i % 2))
  # The runner makes cwd under evidence/tag/cwd/row; varying the evidence path
  # depth changes cwd depth while retaining the selected row and build tree.
  # It receives only the requested row.
  if ((CLEAN)); then
    (ulimit -v 8388608; env -i PATH="$PATH" LANG=C.UTF-8 LC_ALL=C.UTF-8 TZ=UTC SELFGATE_CPUS=24,26 NELISP_SWEEP_PAD="$PADVAL" \
      python3 "$RUNNER" --tag "$TAG" --root "$ROOT" --binary "$BIN" --dump "$DUMP" --tests-root "$ROW" --evidence "$EVID") >"$OUT/run-$i.log" 2>&1
  else
    (ulimit -v 8388608; SELFGATE_CPUS=24,26 NELISP_SWEEP_PAD="$PADVAL" \
      python3 "$RUNNER" --tag "$TAG" --root "$ROOT" --binary "$BIN" --dump "$DUMP" --tests-root "$ROW" --evidence "$EVID") >"$OUT/run-$i.log" 2>&1
  fi
  SUMMARY="$EVID/$TAG/summary.json"
  if ! python3 -c 'import json,sys; x=json.load(open(sys.argv[1])); r=x.get("par-buffer-marker-lifetime",{}); sys.exit(0 if r.get("exit")==0 and r.get("completed") and r.get("matches_gnu") else 1)' "$SUMMARY"; then
    FAIL=$((FAIL+1))
    printf 'FAIL layout=%d pad=%d clean_env=%d evidence_depth=%d evidence_extra=%d summary=%s\n' "$i" "$PAD" "$CLEAN" "$DEPTH" "$EXTRA" "$SUMMARY"
    cat "$SUMMARY" 2>/dev/null || cat "$OUT/run-$i.log"
    break
  fi
  PASS=$((PASS+1))
  printf 'PASS layout=%d pad=%d clean_env=%d evidence_depth=%d evidence_extra=%d\n' "$i" "$PAD" "$CLEAN" "$DEPTH" "$EXTRA"
done
printf 'SWEEP_REQUESTED=%d RUNS=%d FAIL=%d PASS=%d\n' "$N" "$RUNS" "$FAIL" "$PASS"
((FAIL == 0))
