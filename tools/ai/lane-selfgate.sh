#!/bin/bash
# lane-selfgate.sh: the checks every cloud or local lane runs before it pushes.
#
# Usage, from the repository root of a lane that has built target/nelisp and
# baked build/nemacs-runtime.dump:
#   tools/ai/lane-selfgate.sh BASE_REF [TARGET_ROW...]
#   tools/ai/lane-selfgate.sh BASE_REF --rows ROW...
#   tools/ai/lane-selfgate.sh BASE_REF --quick [ROW...]
#
# --rows and --quick are iteration checks: run par and the usual structural
# checks, but measure only the requested Ir rows (none with plain --quick).
# Selected rows must stay within the normal regression limit; they need not
# improve. Write bench/selfgate/iteration-receipt.txt, never the final receipt.
# With no explicit base, iteration commands use SELFGATE_BASE or @{upstream}.
# The unfiltered command remains mandatory for the final receipt.
#
# BASE_REF is the base the lane started from (for example
# origin/lane/speed-base-r58). TARGET_ROWs must improve on their baselines
# or provide the first checked measurement for a newly supported workload.
#
# Checks, each recorded in the receipt:
#   vendor   no file under vendor/ is modified, deleted or renamed
#   rust     zero *.rs files in the tree
#   pins     no name removed from tools/ai/*pin*.txt; no name removed from
#            the vendor-owned lists in lisp/nelisp-stdlib-list.el
#   goldens  every added or changed test/*.gnu (and the .gnu of every changed
#            test/*.el) reproduces on GNU Emacs 31.1 ($SELFGATE_EMACS),
#            run from an unrelated cwd with a fresh HOME and TMPDIR
#   par      every par row runs against the baked runtime dump and matches
#            its .gnu golden (tools/ai/selfgate/run-par-dump-rows.py); rows
#            that passed on BASE_REF and fail here are reported as LOST
#   bare     cl-subseq and both artifact compiler kinds in a fresh bare boot
#   size     make binary-size-ratchet
#   unsafe   make unsafe-inventory
#   ir       every row in tools/ai/selfgate/ir-baseline.tsv (row sk loads a
#            generated Japanese UTF-8 source fixture) stays within
#            +0.3% of its baseline Ir; every TARGET_ROW drops below baseline
#
# The receipt is written to bench/selfgate/receipt.txt.  Commit it alone, as
# the last commit, before pushing:
#   git add bench/selfgate/receipt.txt && git commit -m "Self-gate receipt"
# Intake rejects a push whose last commit is not such a receipt, whose
# receipt does not name the tree of the commit before it, or whose status is
# not PASS.  Exit status: 0 on PASS, 1 on FAIL, 2 on usage errors.
#
# No user configuration is used.  Set SELFGATE_CPUS to pin the runs (default
# 0-3), SELFGATE_EMACS for the GNU oracle (default emacs-31.1, then emacs),
# and SELFGATE_SKIP_PAR=1 only for a quick local pre-check (the receipt then
# says SKIPPED and intake rejects it).

set -u
export LC_ALL=C
started=$SECONDS
base=
iteration=0
rows_required=0
targets=
while [ $# -gt 0 ]; do
  case "$1" in
    --quick) iteration=1 ;;
    --rows) iteration=1; rows_required=1 ;;
    --base) shift; [ $# -gt 0 ] || { echo "--base needs a ref" >&2; exit 2; }; base=$1 ;;
    --*) echo "unknown option: $1" >&2; exit 2 ;;
    *)
      if [ -z "$base" ] && git rev-parse --verify -q "$1^{commit}" >/dev/null; then
        base=$1
      else
        targets="${targets:+$targets }$1"
      fi ;;
  esac
  shift
done
if [ "$rows_required" = 1 ] && [ -z "$targets" ]; then
  echo "--rows requires at least one Ir row (use --quick for par only)" >&2; exit 2
fi
if [ -z "$base" ]; then base=${SELFGATE_BASE:-'@{upstream}'}; fi
git rev-parse --verify -q "$base^{commit}" >/dev/null || { echo "unknown base $base" >&2; exit 2; }
if [ "$iteration" = 0 ] && ! git diff --quiet HEAD -- . ':!bench/selfgate/receipt.txt'; then
  echo "commit source changes before generating the final receipt (use --quick while iterating)" >&2
  exit 2
fi
if [ "$iteration" = 0 ] && [ -n "$(git ls-files --others --exclude-standard -- lisp src scripts packages vendor tools test mk Makefile)" ]; then
  echo "commit untracked source files before generating the final receipt" >&2
  exit 2
fi
[ -x target/nelisp ] && [ -f build/nemacs-runtime.dump ] || { echo "build target/nelisp and bake build/nemacs-runtime.dump first" >&2; exit 2; }
# The par rows load the byte-compiled vendor files; a tree without them
# (only a copied binary) fails rows such as par-elc-load for no fault of the
# lane.  Require the full build.
ls vendor/emacs-lisp/emacs-lisp/*.elc >/dev/null 2>&1 || { echo "vendor .elc files missing: run the full build (make) before the self-gate" >&2; exit 2; }

cpus=${SELFGATE_CPUS:-0-3}
emacs=${SELFGATE_EMACS:-$(command -v emacs-31.1 || command -v emacs)}
work=$(mktemp -d "${TMPDIR:-/tmp}/selfgate.XXXXXX")
mkdir -p bench/selfgate
receipt=bench/selfgate/receipt.txt
row_table=tools/ai/selfgate/ir-baseline.tsv
if [ "$iteration" = 1 ]; then
  receipt=bench/selfgate/iteration-receipt.txt
  row_table=$work/selected.tsv
  : > "$row_table"
  for row in $targets; do
    if ! awk -F '\t' -v row="$row" '$1==row {found=1} END {exit !found}' tools/ai/selfgate/ir-baseline.tsv; then
      echo "unknown Ir row: $row" >&2; exit 2
    fi
  done
  awk -F '\t' -v rows=" $targets " 'index(rows, " " $1 " ") && $1 !~ /^#/ {print}' \
    tools/ai/selfgate/ir-baseline.tsv > "$row_table"
fi
status=PASS
lines=()
note() { lines+=("$1"); echo "$1"; }
fail() { status=FAIL; note "FAIL $1"; }

# --- vendor -----------------------------------------------------------
v=$(git diff --name-only --diff-filter=MDR "$base" -- vendor/)
if [ -n "$v" ]; then fail "vendor: modified: $(echo $v)"; else note "ok vendor"; fi

# --- rust -------------------------------------------------------------
r=$(git ls-files '*.rs' | wc -l)
if [ "$r" -ne 0 ]; then fail "rust: $r .rs files"; else note "ok rust"; fi

# --- pins ------------------------------------------------------------
pinrm=$(git diff "$base" -- 'tools/ai/*pin*.txt' | grep -E '^-[^-]' | sed 's/^-//' | sed '/^[[:space:]]*$/d')
stdrm=$(git diff "$base" -- lisp/nelisp-stdlib-list.el | grep -E '^-[^-]' | sed 's/^-//' | tr -s ' ()' '\n' | sed '/^[[:space:]]*$/d' | sort -u)
stdadd=$(git diff "$base" -- lisp/nelisp-stdlib-list.el | grep -E '^\+[^+]' | sed 's/^+//' | tr -s ' ()' '\n' | sed '/^[[:space:]]*$/d' | sort -u)
stdgone=$(comm -23 <(echo "$stdrm") <(echo "$stdadd") | grep -v -E '^;|^"' | head -20)
if [ -n "$pinrm" ] || [ -n "$stdgone" ]; then
  fail "pins: removed pinned or vendor-owned names: $(echo $pinrm $stdgone)"
else note "ok pins"; fi

# --- goldens -------------------------------------------------------------
gl=$( { git diff --name-only --diff-filter=AM "$base" -- 'test/*.gnu';
        git diff --name-only --diff-filter=AM "$base" -- 'test/*.el' | sed 's/\.el$/.gnu/'; } | sort -u)
gbad=""; gn=0
for g in $gl; do
  [ -f "$g" ] || continue
  el=${g%.gnu}.el; [ -f "$el" ] || continue
  gn=$((gn+1)); d=$work/g/$(basename "${g%.gnu}"); mkdir -p "$d/home" "$d/tmp" "$d/cwd"
  (cd "$d/cwd" && env -u TZ HOME="$d/home" TMPDIR="$d/tmp" timeout 300 "$emacs" -Q --batch -l "$OLDPWD/$el" > "$d/out" 2> "$d/err")
  cmp -s "$d/out" "$g" || gbad="$gbad $(basename "$g")"
done
if [ -n "$gbad" ]; then fail "goldens: differ from GNU:$gbad"; else note "ok goldens ($gn checked with $("$emacs" --version | head -1))"; fi

# --- par ---------------------------------------------------------------
if [ "${SELFGATE_SKIP_PAR:-0}" = 1 ]; then
  status=FAIL; note "SKIPPED par (SELFGATE_SKIP_PAR=1; not accepted by intake)"
else
  par_ok=1
  SELFGATE_CPUS=$cpus python3 tools/ai/selfgate/run-par-dump-rows.py --tag cand --root . \
    --binary target/nelisp --dump build/nemacs-runtime.dump --evidence "$work/par" > "$work/par.log" 2>&1 || par_ok=0
  if ! bad=$(python3 - "$work/par/cand/summary.json" <<'EOF'
import json, sys
r = json.load(open(sys.argv[1]))
assert isinstance(r, dict) and r, 'par must execute at least one row'
print(' '.join(sorted(k for k, v in r.items() if not (v['matches_gnu'] and v['exit'] == 0 and v['completed']))))
EOF
  ); then par_ok=0; fi
  # Rows already failing on the base are not this lane's fault: compare with
  # the list recorded for the base, if one is present.
  known=$(cat tools/ai/selfgate/par-known-failures.txt 2>/dev/null | sed '/^#/d' | tr '\n' ' ')
  lost=$(comm -23 <(echo $bad | tr ' ' '\n' | sort -u | sed '/^$/d') <(echo $known | tr ' ' '\n' | sort -u))
  if [ "$par_ok" != 1 ]; then fail "par: runner failed or produced no valid rows (see $work/par.log)"
  elif [ -n "$lost" ]; then fail "par: rows failing that pass on the base: $(echo $lost)"
  else note "ok par ($(tail -1 "$work/par.log"))"; fi
fi

# --- bare boot ------------------------------------------------------------
if bash tools/ai/selfgate/run-bare-boot-rows.sh "$PWD" "$PWD/target/nelisp" > "$work/bare.log" 2>&1; then
  note "ok bare boot ($(awk '/^PASS / { print $2 }' "$work/bare.log" | paste -sd ' '))"
else
  fail "bare boot: $(awk '/^FAIL / { print $2 }' "$work/bare.log" | paste -sd ' ')"
  cat "$work/bare.log" >&2
fi

# --- size and unsafe ------------------------------------------------------
# The repository ratchets can already be red on the base (stale baselines),
# so the lane is judged against the base's measured values, recorded in
# tools/ai/selfgate/size-unsafe-baseline.tsv: payload bytes and the number of
# files outside the unsafe kernel.  The binary embeds the build-tree path
# (about 35 times) and the git-describe version, and sections pad in 64-byte
# steps, so the same source built in another directory moves the payload by
# +-64 bytes.  The size check therefore allows 128 bytes (two padding steps)
# over the base; the delta is always printed.  An unsafe increase fails.
make -s binary-size-ratchet > "$work/size.log" 2>&1
payload=$(grep -o 'payload (total minus .text) is [0-9]*' "$work/size.log" | grep -o '[0-9]*$' | head -1)
make -s unsafe-inventory > "$work/unsafe.log" 2>&1
ufiles=$(grep -o '[0-9]* file(s) outside the kernel' "$work/unsafe.log" | grep -o '^[0-9]*' | head -1)
[ -n "$ufiles" ] || { grep -q -i 'unsafe-inventory: *ok\|PASS' "$work/unsafe.log" && ufiles=0; }
bpay=$(awk -F'\t' '$1=="payload"{print $2}' tools/ai/selfgate/size-unsafe-baseline.tsv)
bunsafe=$(awk -F'\t' '$1=="unsafe-files"{print $2}' tools/ai/selfgate/size-unsafe-baseline.tsv)
if [ -z "$payload" ]; then
  if grep -q -i 'pass\|ok' "$work/size.log"; then note "ok size (ratchet passes)"; else fail "size: could not read the payload ($(tail -1 "$work/size.log" | cut -c1-100))"; fi
elif [ "$payload" -gt $((bpay + 128)) ]; then fail "size: payload $payload bytes > base $bpay + 128"
else note "ok size (payload $payload, base $bpay, delta $((payload - bpay)))"; fi
if [ -z "$ufiles" ]; then fail "unsafe: could not read the inventory ($(tail -1 "$work/unsafe.log" | cut -c1-100))"
elif [ "$ufiles" -gt "$bunsafe" ]; then fail "unsafe: $ufiles files outside the kernel > base $bunsafe"
else note "ok unsafe ($ufiles <= base $bunsafe)"; fi

# --- ir -------------------------------------------------------------------
case " $targets " in
  *" spp "*)
    if taskset -c "${cpus%%[,-]*}" target/nelisp --cold-load-from build/nemacs-runtime.dump \
        --eval "(progn (nemacs-runtime-dump-reinit)
                       (unless (byte-code-function-p (symbol-function 'string-prefix-p))
                         (error \"Expected baked string-prefix-p bytecode\"))
                       (kill-emacs 0))" </dev/null; then
      note "ok spp tier (bytecode)"
    else
      fail "spp tier: expected baked string-prefix-p bytecode"
    fi ;;
esac
printf '(selfgate-run)\n' > "$work/ir-window.el"
ir_window() {
  local row=$1 n=$2 prefix=$work/window-$1-$2 deadline=900
  case "$row" in orgjp|orgen) deadline=3600;; esac
  (
    ulimit -v 8388608
    unset PCF_CLIENT
    export SELFGATE_ROW="$row" SELFGATE_N="$n"
    export PCF_SETUP="$PWD/tools/ai/selfgate/ir-$row-row.el"
    export PCF_INTERVALS="$work/ir-window.el"
    taskset -c "${cpus%%[,-]*}" timeout "$deadline" valgrind --tool=callgrind --vgdb=no --instr-atstart=no \
      --callgrind-out-file="$prefix" target/nelisp \
      --cold-load-from build/nemacs-runtime.dump \
      --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/tools/ai/selfgate/ir-rows.el\" nil t t) (load \"$PWD/tools/ai/word-heap-frames-ir-probe.el\" nil t t))" \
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
  if [ "${3:-}" = window ]; then
    ir_window "$1" "$2"
    return
  fi
  case "$1" in
    cdv|cdr|cdf|cdl)
      local output
      output=$(SELFGATE_EMACS="$emacs" CUSTOM_ROWS_CPU="${cpus%%[,-]*}" \
        CUSTOM_ROWS_IR_DIR="$work/custom" bench/custom-rows/run.sh nelisp "$1" "$2" 2>&1) || return
      printf '%s\n' "$output" | awk '/I   refs:/ {gsub(",", "", $NF); print $NF}'
      return ;;
  esac
  local extra=
  # Loading more fixture definitions changes FX registration and disturbs
  # unrelated rows. Load additional fixtures only for their own rows.
  # A new row's fixture goes in tools/ai/selfgate/ir-ROW-row.el and is loaded
  # here for that row only; do not add a case arm below for it (parallel lanes
  # editing the arms conflicted at every merge).  The arms are older rows.
  [ -f "$PWD/tools/ai/selfgate/ir-$1-row.el" ] && extra=" (load \"$PWD/tools/ai/selfgate/ir-$1-row.el\" nil t t)"
  case "$1" in
    sbr|nas) extra=" (load \"$PWD/tools/ai/selfgate/ir-regexp-syntax-rows.el\" nil t t)" ;;
    mle) extra=" (load \"$PWD/tools/ai/selfgate/ir-mle-row.el\" nil t t)" ;;
    maw) extra=" (load \"$PWD/tools/ai/selfgate/ir-maw-row.el\" nil t t)" ;;
    eld) extra=" (load \"$PWD/tools/ai/selfgate/ir-eld-row.el\" nil t t)" ;;
    tbi) extra=" (load \"$PWD/tools/ai/selfgate/ir-tbi-row.el\" nil t t)" ;;
    sle) extra=" (load \"$PWD/tools/ai/selfgate/ir-sle-row.el\" nil t t)" ;;
    md5l) extra=" (load \"$PWD/tools/ai/selfgate/ir-md5l-row.el\" nil t t)" ;;
    dvr|dcn) extra=" (load \"$PWD/tools/ai/selfgate/ir-definer-rows.el\" nil t t)" ;;
    cmdp) extra=" (load \"$PWD/tools/ai/selfgate/ir-commandp-row.el\" nil t t)" ;;
  esac
  local output_log=$work/ir-$1-$2.log
  if ! ( ulimit -v 8388608; SELFGATE_ROW=$1 SELFGATE_N=$2 taskset -c "${cpus%%[,-]*}" \
      timeout 900 valgrind --tool=callgrind --vgdb=no --callgrind-out-file=/dev/null target/nelisp \
      --cold-load-from build/nemacs-runtime.dump \
      --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/tools/ai/selfgate/ir-rows.el\" nil t t)$extra (selfgate-run))" \
      </dev/null ) > "$output_log" 2>&1; then
    return 1
  fi
  awk -v row="$1" -v policy="${3:-}" '
      /^ELD-COMPLETE$/ { complete = 1 }
      /^IR-ROW-COMPLETE$/ { verified = 1 }
      /refs:/ { gsub(",", "", $NF); refs = $NF }
      END { if ((row != "eld" || complete) && (policy == "" || verified)) print refs }' "$output_log"
}
# Row sk loads generated sources; generate them outside the measured process.
export SELFGATE_SKDIR=$work/sk
python3 tools/ai/selfgate/gen-sk-fixture.py "$SELFGATE_SKDIR" || fail "ir: could not generate the sk fixture"
if grep -Eq '^org(jp|en)[[:space:]]' "$row_table"; then
  export SELFGATE_ORGMB1_DIR=$work/orgmb1
  mkdir -p "$SELFGATE_ORGMB1_DIR"
  python3 tools/ai/selfgate/gen-orgmb1-fixture.py "$SELFGATE_ORGMB1_DIR" ||
    fail "ir: could not generate the Org fixtures"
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
if grep -q $'^ldsw\t' "$row_table"; then
  export SELFGATE_LDSWDIR=$work/ldsw
  mkdir -p "$SELFGATE_LDSWDIR" "$work/ldsw-home" "$work/ldsw-tmp"
  ( HOME="$work/ldsw-home" TMPDIR="$work/ldsw-tmp" taskset -c "${cpus%%[,-]*}" \
      target/nelisp --cold-load-from build/nemacs-runtime.dump \
      --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/tools/ai/selfgate/ir-ldsw-row.el\" nil t t) (selfgate-ldsw-prepare) (princ \"LDSW-READY\\n\"))" \
      </dev/null > "$work/ldsw.log" 2>&1 )
  grep -qx 'LDSW-READY' "$work/ldsw.log" || fail "ir: could not compile the ldsw fixture"
fi
if grep -q $'^bcm\t' "$row_table"; then
  bcm_dir=$work/bcm
  export SELFGATE_BCM_ELC=$bcm_dir/bytecode-mode-line-fixture.elc
  mkdir -p "$bcm_dir/home" "$bcm_dir/tmp"
  cp bench/census/bytecode-mode-line-fixture.el "$bcm_dir/bytecode-mode-line-fixture.el"
  if ( ulimit -v 8388608
       HOME="$bcm_dir/home" TMPDIR="$bcm_dir/tmp" taskset -c "${cpus%%[,-]*}" \
         "$emacs" -Q --batch \
         --eval "(progn (require 'bytecomp) (setq byte-compile-error-on-warn t) (unless (byte-compile-file \"$bcm_dir/bytecode-mode-line-fixture.el\") (kill-emacs 1)))" \
         > "$bcm_dir/compile.log" 2>&1 ) && [ -s "$SELFGATE_BCM_ELC" ]; then
    note "ok bcm fixture compiled with $emacs"
  else
    fail "ir: could not compile the bcm fixture with GNU Emacs"
    cat "$bcm_dir/compile.log" >&2
  fi
fi
if grep -q $'^trl\t' "$row_table"; then
  export SELFGATE_TRAMP_ELC_DIR=$work/trl
  if ! python3 tools/ai/selfgate/lane_par_bytecode.py --root "$PWD" \
      --destination "$SELFGATE_TRAMP_ELC_DIR" --emacs "$emacs" \
      > "$work/tramp-prepare.log" 2>&1; then
    fail "ir: could not compile the private Tramp fixture"
  fi
fi
irtab=$work/ir.tsv; : > "$irtab"
while IFS=$'\t' read -r row n baseline policy; do
  case "$row" in ''|'#'*) continue;; esac
  # Windowed rows start Callgrind after preparation, so there is no setup
  # to subtract. Keep the client-request and loop overhead in the count.
  if [ "$policy" = window ]; then
    a=0
  else
    a=$(ir_once "$row" 0 "$policy")
  fi
  b=$(ir_once "$row" "$n" "$policy")
  if [ -z "$a" ] || [ -z "$b" ]; then fail "ir: $row did not run"; continue; fi
  per=$(( (b - a) / n ))
  if [ "$per" -le 0 ]; then
    printf '%s\t%s\t%s\tinvalid\n' "$row" "$baseline" "$per" >> "$irtab"
    fail "ir: $row non-positive instruction delta ($per)"
    continue
  fi
  if [ "$baseline" = new ]; then
    if git show "$base:tools/ai/selfgate/ir-baseline.tsv" |
        awk -F '\t' -v row="$row" '$1==row && $3!="new" { found=1 } END { exit !found }'; then
      fail "ir: $row already has a baseline"
    elif [ "$per" -le 0 ]; then
      fail "ir: $row did not measure positive instructions"
    else
      printf '%s\t%s\t%s\t%s\n' "$row" new "$per" n/a >> "$irtab"
    fi
    continue
  fi
  pct=$(awk -v p="$per" -v q="$baseline" 'BEGIN{printf "%+.2f", (p-q)*100/q}')
  printf '%s\t%s\t%s\t%s\n' "$row" "$baseline" "$per" "$pct" >> "$irtab"
  is_target=0; for t in $targets; do [ "$t" = "$row" ] && is_target=1; done
  if [ $is_target = 1 ] && [ "$iteration" = 0 ]; then
    awk -v p="$per" -v q="$baseline" 'BEGIN{exit !(p < q)}' || fail "ir: target $row did not drop ($per vs $baseline Ir)"
  elif [ "$policy" != report ]; then
    awk -v p="$per" -v q="$baseline" 'BEGIN{exit !(p <= q*1.003)}' || fail "ir: $row $pct% ($per vs $baseline Ir), limit +0.3%"
  fi
done < "$row_table"
for t in $targets; do awk -F '\t' -v row="$t" '$1==row {found=1} END {exit !found}' "$irtab" || fail "ir: target $t is not a row in ir-baseline.tsv"; done
note "ir rows: $(awk -F'\t' '{printf "%s %s%% ", $1, $4}' "$irtab")"

# --- receipt -----------------------------------------------------------------
{
  if [ "$iteration" = 1 ]; then
    echo "selfgate-iteration-receipt v1"
    echo "scope: iteration only; full self-gate required before final receipt"
  else
    echo "selfgate-receipt v1"
  fi
  echo "binary-sha256: $(sha256sum target/nelisp | cut -d' ' -f1)"
  echo "dump-sha256: $(sha256sum build/nemacs-runtime.dump | cut -d' ' -f1)"
  echo "worktree-diff-sha256: $(git diff HEAD --binary | sha256sum | cut -d' ' -f1)"
  echo "evidence: $work"
  echo "status: $status"
  echo "tree: $(git rev-parse HEAD^{tree})"
  echo "commit: $(git rev-parse HEAD)"
  echo "base: $(git rev-parse "$base")"
  echo "targets: ${targets:-none}"
  echo "date: $(date -u +%Y-%m-%dT%H:%MZ)"
  echo "elapsed-seconds: $((SECONDS - started))"
  printf '%s\n' "${lines[@]}"
  echo "ir-table:"
  sed 's/^/  /' "$irtab"
} > "$receipt"
echo "receipt: $receipt ($status)"
echo "evidence: $work"
[ "$status" = PASS ]
