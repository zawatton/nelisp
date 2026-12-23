#!/usr/bin/env bash
# Shared authoritative IR measurement runner for the lane self-gate and intake refresh.
# Compatibility: measure-ir.sh [repeat-count] [ROW...]
# stdout TSV: repeat, row, iterations, old baseline, measured Ir/call, seconds, a, b.
# Set MEASURE_IR_ORG_SCALE=1 for the gate-only Japanese Org scaling acceptance check.
# SELFGATE_IR_KEEP_WORK=1 also retains whole-row instruction profiles for
# Callgrind rows, suitable for callgrind-row-delta.py (N minus N=0).
# MEASURE_IR_TREE selects another already built runtime while retaining this
# harness. MEASURE_IR_WORK_DIR is an exclusive, repeatable fixture pathname;
# it must not exist, and is removed on exit unless KEEP_WORK is requested.
set -euo pipefail
harness=$(cd -- "$(dirname "$0")/../../.." && pwd)
ir_tools=$harness/tools/ai/selfgate
cd -- "${MEASURE_IR_TREE:-$harness}"
export LC_ALL=C
repeats=${1:-3}
if [ "$#" -gt 0 ]; then shift; fi
selected="$*"
for wanted in "$@"; do
  awk -F '\t' -v row="$wanted" '$1==row {found=1} END {exit !found}' "$ir_tools/ir-baseline.tsv" || {
    echo "measure-ir: unknown row $wanted" >&2; exit 2;
  }
done
[[ $repeats =~ ^[1-9][0-9]*$ ]] || { echo "measure-ir: repeat-count must be a positive integer" >&2; exit 2; }
cpus=${SELFGATE_CPUS:-0-3}
taskset -pc "${cpus%%[,-]*}" "$BASHPID" >/dev/null
emacs=${SELFGATE_EMACS:-$(command -v emacs-31.1 || command -v emacs)}
for deadline in "${MEASURE_IR_WINDOW_DEADLINE:-}" "${MEASURE_IR_ORG_DEADLINE:-}"; do
  [ -z "$deadline" ] || [[ $deadline =~ ^[1-9][0-9]*$ ]] || {
    echo "measure-ir: invalid window deadline" >&2; exit 2;
  }
done
[ -x target/nelisp ] && [ -s build/nemacs-runtime.dump ] || {
  echo "measure-ir: provide the pinned runtime binary and dump first" >&2; exit 2;
}
# These rows require a staged application, not merely the reader/dump. Reject
# missing inputs before preparing fixtures or launching any measured process.
# Explicit allow-missing diagnostics keep their existing per-row skip behavior.
if [ "${MEASURE_IR_ALLOW_MISSING:-0}" != 1 ] &&
   { [ -z "$selected" ] || [[ " $selected " == *" skn "* ]] ||
     [[ " $selected " == *" skjs "* ]]; } &&
   grep -Eq $'^(skn|skjs)\t' "$ir_tools/ir-baseline.tsv"; then
  # loaddefs-generate marks its autoload source no-byte-compile; either
  # representation is valid for the fixture's ordinary load operation.
  if [ -z "${SELFGATE_DDSKK:-}" ] ||
     { [ ! -s "$SELFGATE_DDSKK/skk-autoloads.el" ] &&
       [ ! -s "$SELFGATE_DDSKK/skk-autoloads.elc" ]; } ||
     [ ! -s "$SELFGATE_DDSKK/skk.elc" ]; then
    echo "measure-ir: skn/skjs require staged SELFGATE_DDSKK; see tools/ai/selfgate/stage-skn.sh" >&2
    exit 2
  fi
fi
# A source fallback made gelc 5.5x larger without any runtime change. Both
# entrypoints must measure the same pinned artifact set.
if grep -q $'^gelc\t' "$ir_tools/ir-baseline.tsv"; then
  gui=${NELISP_HOME:-$PWD}/packages/nelisp-gui-xcb/src/nelisp-gui-pango.el
  [ -s "${gui}c" ] && [ ! "$gui" -nt "${gui}c" ] || {
    echo "measure-ir: gelc requires the pin's GUI .elc sidecars with fresh mtimes" >&2; exit 2;
  }
fi
# Use local scratch by default, or one NELISP_SCRATCH root for paired trees.
if [ -n "${MEASURE_IR_WORK_DIR:-}" ]; then
  # A pair must use the identical pathname, not two random names of equal
  # length. Create exclusively: an existing path may belong to another run.
  mkdir -p -- "$(dirname -- "$MEASURE_IR_WORK_DIR")"
  mkdir -- "$MEASURE_IR_WORK_DIR" || { echo "measure-ir: work directory already exists" >&2; exit 2; }
  work=$MEASURE_IR_WORK_DIR
elif [ -n "${NELISP_SCRATCH:-}" ]; then
  mkdir -p -- "$NELISP_SCRATCH"
  work=$(mktemp -d "${NELISP_SCRATCH%/}/irref.XXXX")
else
  mkdir -p .lane-tmp
  work=$(mktemp -d "$PWD/.lane-tmp/irref.XXXX")
fi
# Dired and other callers change default-directory while using TMPDIR.
# Keep all exported fixture paths valid after those directory changes.
work=$(cd -- "$work" && pwd)
export TMPDIR=$work
export SELFGATE_FIXTURE_ROOT=$work
unset PADLAYOUT SELFGATE_PMC_PARENT_ONLY PCF_CLIENT
cleanup() {
  if [ "${SELFGATE_IR_KEEP_WORK:-0}" = 1 ]; then
    echo "work: $work" >&2
  else
    rm -rf -- "$work"
  fi
}
trap cleanup EXIT
ulimit -v 8388608
fail() { echo "FAIL $*" >&2; exit 1; }
note() { echo "$*" >&2; }
# Child runtimes must see the same environment from the gate and refresh.
# In particular, caller-only MEASURE_IR_*, REFRESH_*, and wrapper variables
# must not perturb getenv/process-environment work inside a measured row.
build_child_env() {
  CHILD_ENV=(env -i "PATH=$PATH" "HOME=$HOME" "TMPDIR=$work" "PWD=$PWD"
    "LC_ALL=C" "NELISP_HOME=${NELISP_HOME:-$PWD}")
  local key
  for key in SELFGATE_FIXTURE_ROOT SELFGATE_SKDIR SELFGATE_SKDDIR SELFGATE_DFRDIR SELFGATE_ORGMB1_DIR SELFGATE_LDSWDIR \
      SELFGATE_BCM_ELC SELFGATE_DDSKK SELFGATE_LDSW_MODE SELFGATE_NCML_ELC \
      SELFGATE_NCML_DISABLE_JIT SELFGATE_NC_WORKLOAD SELFGATE_NC_TIER \
      CUSTOM_ROWS_FIXTURES; do
    if [[ ${!key+x} ]]; then CHILD_ENV+=("$key=${!key}"); fi
  done
}
printf '(selfgate-run)\n' > "$work/ir-window.el"
ir_window() {
  local setup="$ir_tools/ir-$1-row.el"
  # A shared fixture can prepare its row while ir-rows.el is loaded.
  if [[ $1 == natcall-* ]]; then setup=/dev/null; fi
  # Native VC polling can add one accept-process-output pass (0.172% spread
  # at the required cold N=1). Keep its deterministic legacy window.
  if [ "$1" = vcd ] && [ "${SELFGATE_IR_BACKEND:-pmc}" = pmc ]; then
    SELFGATE_IR_BACKEND=callgrind ir_window "$@"
    return
  fi
  if [ "${SELFGATE_IR_BACKEND:-pmc}" = pmc ]; then
    source "$ir_tools/pmc-ir.sh"
    selfgate_pmc_prepare || return
    local row=$1 n=$2 control prefix a b
    # Count N window trips minus zero counted trips. Both processes execute
    # identical setup, work and postconditions, but the event is enabled only
    # inside the marked window (immediately stopped in the zero control).
    # Never subtract huge, variable setup totals from gcl's small GC window.
    # N may also be a fixture size (Org), rather than an iteration count.
    for control in 1 0; do
      prefix=$work/pmc-window-$row-$n-$control
      build_child_env
      ( ulimit -v 8388608
        "${CHILD_ENV[@]}" SELFGATE_ROW="$row" SELFGATE_N="$n" \
          SELFGATE_PMC_CONTROL="$control" SELFGATE_PMC_WINDOW=1 \
          PCF_SETUP="$setup" \
          PCF_INTERVALS="$ir_tools/pmc-window.el" \
          taskset -c "${cpus%%[,-]*}" timeout 3600 setarch "$(uname -m)" -R "$work/pmcrun" target/nelisp \
          --cold-load-from build/nemacs-runtime.dump \
          --eval "(progn (nemacs-runtime-dump-reinit) (load \"$ir_tools/ir-rows.el\" nil t t) (load \"$harness/tools/ai/word-heap-frames-ir-probe.el\" nil t t))" </dev/null
      ) > "$prefix.log" 2>&1 || return 1
      grep -Fxq 'PCF-IR-DONE 11' "$prefix.log" &&
        grep -Fxq 'IR-ROW-COMPLETE' "$prefix.log" || return 1
      grep -Fxq "PMC-WINDOW-COMPLETE $n" "$prefix.log" || return 1
      b=$(selfgate_pmc_refs "$prefix.log") || return
      [ "$control" = 1 ] && a=$b
    done
    [ "$b" -gt "$a" ] || return 1
    echo "$((b - a))"
    return
  fi
  [ "${SELFGATE_IR_BACKEND:-pmc}" = callgrind ] || return 2
  local row=$1 n=$2 prefix=$work/window-$1-$2 deadline=${MEASURE_IR_WINDOW_DEADLINE:-2700}
  case "$row" in orgjp|orgen) deadline=${MEASURE_IR_ORG_DEADLINE:-3600};; esac
  build_child_env
  (
    ulimit -v 8388608
    "${CHILD_ENV[@]}" SELFGATE_ROW="$row" SELFGATE_N="$n" \
      PCF_SETUP="$setup" \
      PCF_INTERVALS="$work/ir-window.el" \
      taskset -c "${cpus%%[,-]*}" timeout "$deadline" valgrind --tool=callgrind --vgdb=no --instr-atstart=no \
      --callgrind-out-file="$prefix" target/nelisp \
      --cold-load-from build/nemacs-runtime.dump \
      --eval "(progn (nemacs-runtime-dump-reinit) (load \"$ir_tools/ir-rows.el\" nil t t) (load \"$harness/tools/ai/word-heap-frames-ir-probe.el\" nil t t))" \
      </dev/null
  ) > "$prefix.log" 2>&1 || return
  grep -Fxq 'PCF-IR-DONE 11' "$prefix.log" &&
    grep -Fxq 'IR-ROW-COMPLETE' "$prefix.log" || return
  awk '
    FNR == 1 { interval = 0 }
    /^desc: Trigger: Client Request: PCF-END$/ { interval = 1 }
    /^summary:/ && interval { refs = $2; matches++ }
    END { if (matches == 1) print refs }
  ' "$prefix".*
}
ir_once() {
  # PMC's cold-load subtraction produced a +0.65% ldsw outlier while
  # alternating three-run medians and Callgrind both showed an improvement.
  # Keep the same workload and budget, using the deterministic legacy counter.
  if [ "$1" = ldsw ] && [ "${SELFGATE_IR_BACKEND:-pmc}" = pmc ]; then
    SELFGATE_IR_BACKEND=callgrind ir_once "$@"
    return
  fi
  # pf-insert is sensitive to heap placement under native execution. The
  # unchanged control alone moves ~1.6% when identical no-op setup is added
  # to both N=0 and N=2000; paired Callgrind stays within 0.01%. Count the
  # same inserts with the deterministic counter, retaining the +0.3% cap.
  if [ "$1" = pf-insert ] && [ "${SELFGATE_IR_BACKEND:-pmc}" = pmc ]; then
    SELFGATE_IR_BACKEND=callgrind ir_once "$@"
    return
  fi
  # A fixed 40 ms child delay changes how much polling executes natively.
  # Keep the legacy timing-dependent workload instead of moving its budget.
  if [ "$1" = prw ] && [ "${SELFGATE_IR_BACKEND:-pmc}" = pmc ]; then
    SELFGATE_IR_BACKEND=callgrind ir_once "$@"
    return
  fi
  if [ "${3:-}" = window ]; then
    ir_window "$1" "$2"
    return
  fi
  case "$1" in
    cdv|cdr|cdf|cdl)
      local output
      if [ "${SELFGATE_IR_BACKEND:-pmc}" = pmc ]; then
        source "$ir_tools/pmc-ir.sh"
        selfgate_pmc_prepare || return
      fi
      build_child_env
      output=$("${CHILD_ENV[@]}" SELFGATE_ROW="$1" SELFGATE_N="$2" \
        SELFGATE_IR_BACKEND="${SELFGATE_IR_BACKEND:-pmc}" SELFGATE_PMCRUN="$work/pmcrun" \
        SELFGATE_EMACS="$emacs" CUSTOM_ROWS_CPU="${cpus%%[,-]*}" \
        CUSTOM_ROWS_IR_DIR="$work/custom" bench/custom-rows/run.sh nelisp "$1" "$2" 2>&1) || return
      printf '%s\n' "$output" | awk '/^instr=[0-9]+ rc=0$/ { sub(/^instr=/, "", $1); print $1 }
        /I   refs:/ {gsub(",", "", $NF); print $NF}'
      return ;;
  esac
  local runner=(valgrind --tool=callgrind --vgdb=no --callgrind-out-file=/dev/null)
  if [ "${SELFGATE_IR_KEEP_WORK:-0}" = 1 ]; then
    runner=(valgrind --tool=callgrind --vgdb=no --dump-instr=yes
      "--callgrind-out-file=$work/whole-$1-$2.cg")
  fi
  case "${SELFGATE_IR_BACKEND:-pmc}" in
    pmc)
      source "$ir_tools/pmc-ir.sh"
      selfgate_pmc_prepare || return
      runner=(setarch "$(uname -m)" -R "$work/pmcrun")
      # The old parser returned only the parent Callgrind summary. Preserve
      # that scope for rows whose measured work launches external programs.
      case "$1" in drd|dired-500|dired-first-change-500)
        runner=(env SELFGATE_PMC_PARENT_ONLY=1 "${runner[@]}") ;;
      esac ;;
    callgrind) ;;
    *) echo "unknown SELFGATE_IR_BACKEND" >&2; return 2 ;;
  esac
  local extra=
  # Loading more fixture definitions changes FX registration and disturbs
  # unrelated rows. Load additional fixtures only for their own rows.
  # A new row's fixture goes in tools/ai/selfgate/ir-ROW-row.el and is loaded
  # here for that row only; do not add a case arm below for it (parallel lanes
  # editing the arms conflicted at every merge).  The arms are older rows.
  [ -f "$ir_tools/ir-$1-row.el" ] && extra=" (load \"$ir_tools/ir-$1-row.el\" nil t t)"
  case "$1" in
    sbr|nas) extra=" (load \"$ir_tools/ir-regexp-syntax-rows.el\" nil t t)" ;;
    mle) extra=" (load \"$ir_tools/ir-mle-row.el\" nil t t)" ;;
    maw) extra=" (load \"$ir_tools/ir-maw-row.el\" nil t t)" ;;
    eld) extra=" (load \"$ir_tools/ir-eld-row.el\" nil t t)" ;;
    tbi) extra=" (load \"$ir_tools/ir-tbi-row.el\" nil t t)" ;;
    sle) extra=" (load \"$ir_tools/ir-sle-row.el\" nil t t)" ;;
    md5l) extra=" (load \"$ir_tools/ir-md5l-row.el\" nil t t)" ;;
    dvr|dcn) extra=" (load \"$ir_tools/ir-definer-rows.el\" nil t t)" ;;
    cmdp) extra=" (load \"$ir_tools/ir-commandp-row.el\" nil t t)" ;;
  esac
  local log="$work/ir-$1-$2.log"
  local args=(--cold-load-from build/nemacs-runtime.dump
    --eval "(progn (nemacs-runtime-dump-reinit) (load \"$ir_tools/ir-rows.el\" nil t t)$extra (selfgate-run))")
  if [ "${3:-}" = startup ]; then
    local form
    form=$(sed -n 's/^;; startup-eval: //p' "$ir_tools/ir-rows.el")
    [ -n "$form" ] || return 1
    args=(--eval "$form")
    if [ "$1" = intern-cold-start ]; then
      args=(--cold-load-from build/nemacs-runtime.dump "${args[@]}")
    fi
  fi
  if ! ( ulimit -v 8388608; build_child_env; "${CHILD_ENV[@]}" SELFGATE_ROW=$1 SELFGATE_N=$2 taskset -c "${cpus%%[,-]*}" \
      timeout 900 "${runner[@]}" target/nelisp "${args[@]}" \
      </dev/null ) > "$log" 2>&1; then
    cat "$log" >&2
    return 1
  fi
  awk -v row="$1" -v policy="${3:-}" '
      /^ELD-COMPLETE$/ { complete = 1 }
      /^IR-ROW-COMPLETE$/ { verified = 1 }
      /^instr=[0-9]+ rc=0$/ { sub(/^instr=/, "", $1); refs = $1 }
      /refs:/ { gsub(",", "", $NF); refs = $NF }
      END { if ((row != "eld" || complete) && (policy == "" || verified)) print refs }' "$log"
}
start=$SECONDS
# Row sk loads generated sources; generate them outside the measured process.
export SELFGATE_SKDIR=$work/sk
python3 "$ir_tools/gen-sk-fixture.py" "$SELFGATE_SKDIR" || fail "ir: could not generate the sk fixture"
# Row skd: the same sources with the cookie switched to dynamic binding.
export SELFGATE_SKDDIR=$work/skd
mkdir -p "$SELFGATE_SKDDIR"
for f in "$SELFGATE_SKDIR"/sgsk*.el; do
  sed '1s/lexical-binding: t/lexical-binding: nil/' "$f" > "$SELFGATE_SKDDIR/${f##*/}" ||
    fail "ir: could not generate the skd fixture"
done
if grep -Eq '^org(jp|en)[[:space:]]' "$ir_tools/ir-baseline.tsv"; then
  export SELFGATE_ORGMB1_DIR=$work/orgmb1
  mkdir -p "$SELFGATE_ORGMB1_DIR"
  python3 "$ir_tools/gen-orgmb1-fixture.py" "$SELFGATE_ORGMB1_DIR" ||
    fail "ir: could not generate the Org fixtures"
  if [ "${MEASURE_IR_ORG_SCALE:-0}" = 1 ]; then
    org300=$(ir_window orgjp 300)
    org1200=$(ir_window orgjp 1200)
    if [ -z "$org300" ] || [ -z "$org1200" ]; then
      fail "ir: Japanese Org scaling did not run"
    elif awk -v small="$org300" -v big="$org1200" 'BEGIN {exit !(small > 0 && big > 0 && big * 10 <= small * 44)}'; then
      note "ok Japanese Org scaling ($org300 to $org1200 Ir, 4.4x limit)"
    else
      fail "ir: Japanese Org scaling ($org300 to $org1200 Ir, 4.4x limit)"
    fi
  fi
fi
export SELFGATE_DFRDIR=$work/dfr
python3 - "$SELFGATE_DFRDIR" <<'PY' || fail "ir: could not generate the dfr fixture"
from pathlib import Path
import sys

directory = Path(sys.argv[1])
directory.mkdir()
for index in range(300):
    extension = "el" if index % 2 == 0 else "elc"
    (directory / f"file-{index:03d}.{extension}").touch()
PY
export SELFGATE_LDSWDIR=$work/ldsw
if { [ -z "$selected" ] || [[ " $selected " == *" ldsw "* ]] || [[ " $selected " == *" ldn1 "* ]]; } &&
   grep -q $'^ldsw\t' "$ir_tools/ir-baseline.tsv"; then
  mkdir -p "$SELFGATE_LDSWDIR" "$work/ldsw-home" "$work/ldsw-tmp"
  ( ulimit -v 8388608
    env -i "PATH=$PATH" "HOME=$work/ldsw-home" "TMPDIR=$work/ldsw-tmp" \
      "PWD=$PWD" LC_ALL=C "NELISP_HOME=${NELISP_HOME:-$PWD}" "SELFGATE_LDSWDIR=$SELFGATE_LDSWDIR" \
      taskset -c "${cpus%%[,-]*}" \
      target/nelisp --cold-load-from build/nemacs-runtime.dump \
      --eval "(progn (nemacs-runtime-dump-reinit) (load \"$ir_tools/ir-ldsw-row.el\" nil t t) (selfgate-ldsw-prepare) (princ \"LDSW-READY\\n\"))" \
      </dev/null > "$work/ldsw.log" 2>&1 )
  grep -qx 'LDSW-READY' "$work/ldsw.log" || fail "ir: could not compile the ldsw fixture"
fi
if grep -q $'^bcm\t' "$ir_tools/ir-baseline.tsv"; then
  bcm_dir=$work/bcm
  export SELFGATE_BCM_ELC=$bcm_dir/bytecode-mode-line-fixture.elc
  mkdir -p "$bcm_dir/home" "$bcm_dir/tmp"
  cp bench/census/bytecode-mode-line-fixture.el "$bcm_dir/bytecode-mode-line-fixture.el"
  if ( ulimit -v 8388608
       env -i "PATH=$PATH" "HOME=$bcm_dir/home" "TMPDIR=$bcm_dir/tmp" \
         "PWD=$PWD" LC_ALL=C "NELISP_HOME=${NELISP_HOME:-$PWD}" \
         taskset -c "${cpus%%[,-]*}" \
         "$emacs" -Q --batch \
         --eval "(progn (require 'bytecomp) (setq byte-compile-error-on-warn t) (unless (byte-compile-file \"$bcm_dir/bytecode-mode-line-fixture.el\") (kill-emacs 1)))" \
         > "$bcm_dir/compile.log" 2>&1 ) && [ -s "$SELFGATE_BCM_ELC" ]; then
    note "ok bcm fixture compiled with $emacs"
  else
    fail "ir: could not compile the bcm fixture with GNU Emacs"
    cat "$bcm_dir/compile.log" >&2
  fi
fi
fixture_seconds=$((SECONDS-start))
printf '# repeat\trow\titerations\told\tmeasured\tseconds\ta\tb\n'
for ((repeat=1; repeat<=repeats; repeat++)); do
  begin=$SECONDS
  while IFS=$'\t' read -r row n baseline policy; do
    case "$row" in ''|'#'*) continue;; esac
    [ -n "$selected" ] && [[ " $selected " != *" $row "* ]] && continue
    row_start=$SECONDS
    if [ "$policy" = window ] || [ "$policy" = startup ]; then a=0; else
      if ! a=$(ir_once "$row" 0 "$policy"); then
        [ "${MEASURE_IR_ALLOW_MISSING:-0}" = 1 ] && { note "skip unsupported row $row (control)"; continue; }
        fail "ir: $row control run failed"
      fi
    fi
    if ! b=$(ir_once "$row" "$n" "$policy"); then
      [ "${MEASURE_IR_ALLOW_MISSING:-0}" = 1 ] && { note "skip unsupported row $row (measurement)"; continue; }
      fail "ir: $row measured run failed"
    fi
    [[ $n =~ ^[1-9][0-9]*$ && $a =~ ^[0-9]+$ && $b =~ ^[0-9]+$ ]] || fail "ir: $row returned malformed counts (a=$a b=$b n=$n)"
    per=$(((b-a)/n))
    [ "$per" -gt 0 ] || fail "ir: $row did not measure positive instructions"
    printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$repeat" "$row" "$n" "$baseline" "$per" "$((SECONDS-row_start))" "$a" "$b"
  done < "$ir_tools/ir-baseline.tsv"
  echo "ir-wall repeat=$repeat seconds=$((SECONDS-begin)) fixtures=$fixture_seconds" >&2
done
echo "ir-total seconds=$((SECONDS-start))" >&2
