#!/bin/bash
# lane-selfgate.sh: the checks every cloud or local lane runs before it pushes.
#
# Usage, from the repository root of a lane that has built target/nelisp and
# baked build/nemacs-runtime.dump:
#   tools/ai/lane-selfgate.sh BASE_REF [TARGET_ROW...]
#
# BASE_REF is the base the lane started from (for example
# origin/lane/speed-base-r58). TARGET_ROWs must improve on their baselines
# or provide the first checked measurement for a newly supported workload.
#
# Checks, each recorded in the receipt:
#   tier-static  (runs first, seconds, no build) tools/ai/selfgate/tier-precheck.py:
#            a defun added or changed since BASE_REF that is called from a
#            native-pinned or subr/bytecode function and has no bytecode cell or
#            pin is listed as a suspect (callee, caller, tier, file:line)
#   vendor   no file under vendor/ is modified, deleted or renamed
#   rust     zero *.rs files in the tree
#   pins     no name removed from tools/ai/*pin*.txt; no name removed from
#            the vendor-owned lists in lisp/nelisp-stdlib-list.el
#   tier     collect live maps from SELFGATE_BASE_PIN and this tree; reject
#            provider demotions (no fallback to a stale committed map) and
#            new functions that run in the fx/bytecode/tree tier (NEWSLOW,
#            unless listed with a reason in tools/ai/selfgate/tier-allow.txt)
#   goldens  every added or changed test/*.gnu (and the .gnu of every changed
#            test/*.el) reproduces on GNU Emacs 31.1 ($SELFGATE_EMACS),
#            run from an unrelated cwd with a fresh HOME and TMPDIR, in the
#            locale and time zone of run-par-dump-rows.py
#   par      every par row runs against the baked runtime dump and matches
#            its .gnu golden (tools/ai/selfgate/run-par-dump-rows.py); rows
#            that passed on BASE_REF and fail here are reported as LOST
#   owed     the host ERT files of tools/ai/selfgate/owed.sh (directcall, gap
#            buffer leaf, Subr object, standalone target) with $EMACS
#   bare     cl-subseq and both artifact compiler kinds in a fresh bare boot
#   specials no function in the bootstrap bundle binds a declared variable
#            lexically (tools/ai/check-bundle-specials.el)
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
# 0-3), SELFGATE_IR_BACKEND=pmc (default) or callgrind, and SELFGATE_EMACS
# for the GNU oracle (default emacs-31.1, then emacs),
# SELFGATE_KEEP_WORK=1 to retain the printed evidence directories and raw Ir logs,
# SELFGATE_IR_CONTROL_TSV, SELFGATE_IR_CONTROL_MANIFEST and
# SELFGATE_IR_CONTROL_ROOT to compare every row with a fresh pinned control.
# The manifest names the base commit and pin_artifacts (relative path: SHA256),
# including the binary, dump and sidecars. The canonical base TSV stays intact.
# SELFGATE_TIER_CPUS for the tier tool's separately permitted CPU set,
# and SELFGATE_SKIP_PAR=1 only for a quick local pre-check (the receipt then
# says SKIPPED and intake rejects it).
# SELFGATE_BASE_PIN must name the built base pin directory (target/nelisp
# and build/nemacs-runtime.dump), including when BASE_REF is a Git ref.
# For a matched fresh base, capture with selfgate/control-ir.py, then set
# SELFGATE_CONTROL_IR to its manifest. Both calls require the same exclusive
# MEASURE_IR_WORK_DIR and inputs. The base commit, artifacts, harness, raw
# arithmetic and all ordered rows are authenticated; every row keeps +0.3%.
# The manifest is embedded in the receipt, not replaced by a manual waiver.

set -u
ulimit -v 8388608 || exit 2
export LC_ALL=C
base=${1:-}
[ -n "$base" ] || { echo "usage: $0 BASE_REF [TARGET_ROW...]" >&2; exit 2; }
shift
targets="$*"
git rev-parse --verify -q "$base^{commit}" >/dev/null || { echo "unknown base $base" >&2; exit 2; }
[ -x target/nelisp ] && [ -f build/nemacs-runtime.dump ] || { echo "build target/nelisp and bake build/nemacs-runtime.dump first" >&2; exit 2; }
# The par rows load the byte-compiled vendor files; a tree without them
# (only a copied binary) fails rows such as par-elc-load for no fault of the
# lane.  Require the full build.
ls vendor/emacs-lisp/emacs-lisp/*.elc >/dev/null 2>&1 || { echo "vendor .elc files missing: run the full build (make) before the self-gate" >&2; exit 2; }

cpus=${SELFGATE_CPUS:-0-3}
emacs=${SELFGATE_EMACS:-$(command -v emacs-31.1 || command -v emacs)}
mkdir -p .lane-tmp
work=$(mktemp -d "$PWD/.lane-tmp/selfgate.XXXXXX")
export TMPDIR=$work
if [ -n "${SELFGATE_CONTROL_IR:-}" ] && [ -n "${SELFGATE_IR_CONTROL_TSV:-}" ]; then
  echo "selfgate: select one fresh-control protocol, not both" >&2
  exit 2
fi
control_table=
control_sha=
if [ -n "${SELFGATE_CONTROL_IR:-}" ]; then
  control_table=$work/control-ir.tsv
  if ! python3 tools/ai/selfgate/control-ir.py validate "$SELFGATE_CONTROL_IR" "$base" > "$control_table"; then
    echo "selfgate: invalid fresh control; no measurement/receipt issued" >&2
    rm -rf -- "$work"
    exit 2
  fi
  control_sha=$(sha256sum "$SELFGATE_CONTROL_IR" | cut -d' ' -f1)
fi
if [ "${SELFGATE_KEEP_WORK:-0}" = 1 ]; then export SELFGATE_IR_KEEP_WORK=1; fi
mkdir -p bench/selfgate
receipt=bench/selfgate/receipt.txt
status=PASS
lines=()
note() { lines+=("$1"); echo "$1"; }
fail() { status=FAIL; note "FAIL $1"; }

# --- tier-static: early, build-free ---------------------------------------
if tsl=$(python3 tools/ai/selfgate/tier-precheck.py "$base" 2>"$work/tier-static.err"); then
  note "ok tier-static ($tsl)"
else
  fail "tier-static: new/changed callees under native/subr/bytecode callers lack a bytecode cell or pin"
  note "$tsl"
  cat "$work/tier-static.err" >&2
fi

# --- word-static: names and addresses spelled as numbers, build-free -------
for check in check-word-address check-name-words; do
  [ -f "tools/ai/$check.py" ] || continue
  if python3 "tools/ai/$check.py" >"$work/$check.out" 2>&1; then
    note "ok $check"
  else
    fail "$check"
    tail -n 20 "$work/$check.out"
  fi
done

# An explicit control is authenticated before any expensive checks. Its row
# metadata still has to match the canonical table at BASE_REF exactly.
control=${SELFGATE_IR_CONTROL_TSV:-}
validate_ir_control() {
  local shared_args=(--shared-root "$PWD")
  [ -z "${SELFGATE_DDSKK:-}" ] || shared_args+=(--ddskk-root "$SELFGATE_DDSKK")
  python3 tools/ai/selfgate/check-ir-control.py \
    --baseline "$work/control-reference.tsv" --control "$control" \
    --base "$(git rev-parse "$base")" \
    --manifest "${SELFGATE_IR_CONTROL_MANIFEST:-}" \
    --pin-root "${SELFGATE_IR_CONTROL_ROOT:-}" "${shared_args[@]}" --out "$control_table"
}
if [ -n "$control" ]; then
  [ -n "${SELFGATE_IR_CONTROL_MANIFEST:-}" ] && [ -n "${SELFGATE_IR_CONTROL_ROOT:-}" ] || {
    echo "ir control: set its manifest and pin root" >&2; exit 2;
  }
  git show "$base:tools/ai/selfgate/ir-baseline.tsv" > "$work/control-reference.tsv" || exit 2
  cmp -s "$work/control-reference.tsv" tools/ai/selfgate/ir-baseline.tsv || {
    echo "ir control: canonical table differs from BASE_REF" >&2; exit 2;
  }
  control_table=$work/control-baseline.tsv
  validate_ir_control > "$work/control.json" || exit 2
  note "ok ir control ($(cat "$work/control.json"))"
fi

# A receipt authenticates HEAD's source tree. Keep running diagnostics on a
# dirty worktree, but never certify that uncommitted code is HEAD's result.
if ! source_state=$(git --no-optional-locks status --porcelain --untracked-files=all \
                    -- . ':!bench/selfgate/receipt.txt'); then
  fail "source: cannot inspect the worktree for receipt provenance"
elif [ -n "$source_state" ]; then
  fail "source: uncommitted files; commit source changes before producing an intake receipt"
fi

# --- vendor -----------------------------------------------------------
v=$(git diff --name-only --diff-filter=MDR "$base"...HEAD -- vendor/)
# The two ledgers grow with every added file; only a removed or changed line counts.
for f in vendor/ORIGIN vendor/SHA256SUMS; do
  [ "$(git diff --numstat "$base"...HEAD -- $f | cut -f2)" = 0 ] && v=$(grep -vx "$f" <<<"$v")
done
if [ -n "$v" ]; then fail "vendor: modified: $(echo $v)"; else note "ok vendor"; fi

# --- rust -------------------------------------------------------------
r=$(git ls-files '*.rs' | wc -l)
if [ "$r" -ne 0 ]; then fail "rust: $r .rs files"; else note "ok rust"; fi

# --- pins ------------------------------------------------------------
pinrm=$(git diff "$base"...HEAD -- 'tools/ai/*pin*.txt' | grep -E '^-[^-]' | sed 's/^-//' | sed '/^[[:space:]]*$/d')
# A function replaced by a builtin leaves the pin list with its row.  It must be
# declared in compall-retired-rows.txt; compall-gen.el refuses a declared name
# whose function cell in the built image is not that builtin.
retired=$(sed -n '/^#/!p' tools/ai/compall-retired-rows.txt 2>/dev/null | awk 'NF >= 3 {print $1}')
[ -z "$pinrm" ] || pinrm=$(printf '%s\n' "$pinrm" | grep -vxF -f <(printf '%s\n' "$retired" | sed '/^$/d') || true)
# A name moved to the other pin file is still pinned (r195: directory-name-p went
# from the image harvest to the boot harvest).
[ -z "$pinrm" ] || pinrm=$(printf '%s\n' "$pinrm" | grep -vxF -f <(cat tools/ai/*pin*.txt) || true)
stdrm=$(git diff "$base"...HEAD -- lisp/nelisp-stdlib-list.el | grep -E '^-[^-]' | sed 's/^-//' | tr -s ' ()' '\n' | sed '/^[[:space:]]*$/d' | sort -u)
stdadd=$(git diff "$base"...HEAD -- lisp/nelisp-stdlib-list.el | grep -E '^\+[^+]' | sed 's/^+//' | tr -s ' ()' '\n' | sed '/^[[:space:]]*$/d' | sort -u)
# Only a name which the base file defines counts, not every word of a removed
# line: r193-2 removed a diagnostic, and the words of its comment stopped it.
stddef=$(git show "$base:lisp/nelisp-stdlib-list.el" | grep -oE "^[[:space:]]*\((cl-)?(def[a-z*-]+|fset)[[:space:]]+'?[^][:space:]()]+" | sed -E "s/.*[[:space:]]'?//" | sort -u)
stdgone=$(comm -23 <(echo "$stdrm") <(echo "$stdadd") | sed "s/^'//" | sort -u | comm -12 - <(echo "$stddef") | head -20)
if [ -n "$pinrm" ] || [ -n "$stdgone" ]; then
  fail "pins: removed pinned or vendor-owned names: $(echo $pinrm $stdgone)"
else note "ok pins"; fi

# --- tier ----------------------------------------------------------------
if [ -z "${SELFGATE_BASE_PIN:-}" ] || [ ! -d "${SELFGATE_BASE_PIN:-}" ]; then
  status=FAIL
  note "tier: FAIL (SELFGATE_BASE_PIN must name the built base pin directory)"
elif SELFGATE_CPUS="${SELFGATE_TIER_CPUS:-$cpus}" tools/ai/selfgate/tier-check.sh "$SELFGATE_BASE_PIN" "$PWD" \
    > "$work/tier.log" 2>&1; then
  note "tier: PASS ($(awk '/^GATE-COUNT / {print}' "$work/tier.log"))"
  note "tier base artifacts: $(sha256sum "$SELFGATE_BASE_PIN/target/nelisp" "$SELFGATE_BASE_PIN/build/nemacs-runtime.dump" | awk '{printf "%s ", $1}')"
  note "tier candidate artifacts: $(sha256sum target/nelisp build/nemacs-runtime.dump | awk '{printf "%s ", $1}')"
else
  status=FAIL
  note "tier: FAIL (see retained .lane-tmp/tier.* maps, check.log and stderr)"
  cat "$work/tier.log" >&2
fi

# --- goldens -------------------------------------------------------------
gl=$( { git diff --name-only --diff-filter=AM "$base"...HEAD -- 'test/*.gnu';
        git diff --name-only --diff-filter=AM "$base"...HEAD -- 'test/*.el' | sed 's/\.el$/.gnu/'; } | sort -u)
gbad=""; gn=0
for g in $gl; do
  [ -f "$g" ] || continue
  el=${g%.gnu}.el; [ -f "$el" ] || continue
  # Goldens with a runner of their own are recorded again by that runner.
  n=$(basename "${g%.gnu}"); own=""
  case $n in
    tty-*) own=no
      # GNU's transient messages make the right waiting time depend on the load.
      for q in 1 1.5 2.5; do LC_ALL=C.UTF-8 TZ=UTC timeout 300 python3 tools/tty-compare.py --quiet $q --gnu "$(command -v "$emacs")" "$n" >/dev/null 2>&1 && { own=yes; break; }; done ;;
    emacs-module-probe) own=no
      # GNU writes the golden again; the script's status also covers GNU's own
      # tests, which depend on the length of TMPDIR.
      : > "$g"  # an old golden must not pass when nothing ran
      LC_ALL=C.UTF-8 TZ=UTC WRITE_GNU=1 timeout 300 bash tools/emacs-module-smoke.sh "$emacs" >/dev/null 2>&1
      cmp -s "$g" <(git show "HEAD:$g") && [ -s "$g" ] && own=yes
      git checkout -q HEAD -- "$g" ;;
  esac
  if [ -n "$own" ]; then gn=$((gn+1)); [ $own = yes ] || gbad="$gbad $(basename "$g")"; continue; fi
  gn=$((gn+1)); d=$work/g/$(basename "${g%.gnu}"); mkdir -p "$d/home" "$d/tmp" "$d/cwd"
  (cd "$d/cwd" && env LC_ALL=C.UTF-8 TZ=UTC HOME="$d/home" TMPDIR="$d/tmp" timeout 300 "$emacs" -Q --batch -l "$OLDPWD/$el" > "$d/out" 2> "$d/err")
  cmp -s "$d/out" "$g" || gbad="$gbad $(basename "$g")"
done
if [ -n "$gbad" ]; then fail "goldens: differ from GNU:$gbad"; else note "ok goldens ($gn checked with $("$emacs" --version | head -1))"; fi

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

# SELFGATE_FAIL_FAST=1: a finding above cannot be waived and the rows below take most of an hour, so stop here (r195).
if [ "${SELFGATE_FAIL_FAST:-0}" = 1 ] && [ $status = FAIL ]; then echo "STOP before the rows: see the FAIL lines above"; exit 1; fi

# --- par ---------------------------------------------------------------
if [ "${SELFGATE_SKIP_PAR:-0}" = 1 ]; then
  status=FAIL; note "SKIPPED par (SELFGATE_SKIP_PAR=1; not accepted by intake)"
else
  SELFGATE_CPUS=$cpus python3 tools/ai/selfgate/run-par-dump-rows.py --tag cand --root . \
    --binary target/nelisp --dump build/nemacs-runtime.dump --evidence "$work/par" > "$work/par.log" 2>&1
  bad=$(python3 - "$work/par/cand/summary.json" <<'EOF'
import json, sys
r = json.load(open(sys.argv[1]))
print(' '.join(sorted(k for k, v in r.items() if not (v['matches_gnu'] and v['exit'] == 0 and v['completed']))))
EOF
)
  # Rows already failing on the base are not this lane's fault: compare with
  # the list recorded for the base, if one is present.
  known=$(cat tools/ai/selfgate/par-known-failures.txt 2>/dev/null | sed '/^#/d' | tr '\n' ' ')
  lost=$(comm -23 <(echo $bad | tr ' ' '\n' | sort -u | sed '/^$/d') <(echo $known | tr ' ' '\n' | sort -u))
  if [ -n "$lost" ]; then fail "par: rows failing that pass on the base: $(echo $lost)"
  else note "ok par ($(tail -1 "$work/par.log"))"; fi
fi

# --- owed -----------------------------------------------------------------
if owed=$(SELFGATE_CPUS=$cpus EMACS=${EMACS:-$emacs} \
          bash tools/ai/selfgate/owed.sh "$work/owed"); then
  note "$owed"
else
  status=FAIL
  note "${owed:-FAIL owed: the runner did not report}"
fi

# --- bare boot ------------------------------------------------------------
if bash tools/ai/selfgate/run-bare-boot-rows.sh "$PWD" "$PWD/target/nelisp" > "$work/bare.log" 2>&1; then
  note "ok bare boot ($(awk '/^PASS / { print $2 }' "$work/bare.log" | paste -sd ' '))"
else
  fail "bare boot: $(awk '/^FAIL / { print $2 }' "$work/bare.log" | paste -sd ' ')"
  cat "$work/bare.log" >&2
fi

# --- bundle specials ------------------------------------------------------
bundle=build/nemacs-bootstrap.el.bytecode
mkdir -p "$work/specials-home"
if [ ! -d "$bundle" ]; then
  fail "bundle specials: $bundle is missing"
elif HOME=$work/specials-home timeout 300 taskset -c "$cpus" "$emacs" --batch -Q -L scripts -L src \
    -l scripts/build-nelisp-bootstrap.el -l tools/ai/check-bundle-specials.el \
    -f check-bundle-specials-batch "$bundle" > "$work/specials.log" 2>&1 \
    && grep -q '^bundle-specials: .* lost=0$' "$work/specials.log"; then
  note "ok bundle specials ($(grep '^bundle-specials: ' "$work/specials.log" | cut -d' ' -f2-))"
else
  fail "bundle specials: $(grep -E '^(LOST|bundle-specials:)' "$work/specials.log" | head -20 | paste -sd ';')"
  tail -n 5 "$work/specials.log" >&2
fi

# --- ir -------------------------------------------------------------------
note "ir backend: ${SELFGATE_IR_BACKEND:-pmc} (vcd/prw/ldsw/pf-insert retain Callgrind)"
if [ -n "$control_table" ]; then
  note "ir reference: fresh control at $base (all rows; unchanged +0.3% cap)"
else
  note "ir reference: historical ir-baseline.tsv"
fi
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
note "ir rows use the shared measure-ir.sh runner"
irraw=$work/ir-measured.tsv
if ! MEASURE_IR_ALLOW_MISSING=0 MEASURE_IR_ORG_SCALE=1 \
    MEASURE_IR_WINDOW_DEADLINE=2700 SELFGATE_CPUS="$cpus" \
    tools/ai/selfgate/measure-ir.sh 1 > "$irraw" 2> "$work/ir-helper.log"; then
  fail "ir: shared measurement helper failed"
fi
while IFS= read -r helper_note; do note "$helper_note"; done < "$work/ir-helper.log"
expected_rows=$work/ir-expected-rows.txt
actual_rows=$work/ir-actual-rows.txt
awk -F '\t' '$1 !~ /^#/ && NF {print $1}' tools/ai/selfgate/ir-baseline.tsv > "$expected_rows"
awk -F '\t' '$1 !~ /^#/ && NF {print $2}' "$irraw" > "$actual_rows"
if ! cmp -s "$expected_rows" "$actual_rows"; then
  fail "ir: shared measurement helper did not return the complete ordered baseline row set"
fi
irtab=$work/ir.tsv; : > "$irtab"
while IFS=$'\t' read -r repeat row n baseline per seconds a b; do
  case "$repeat" in ''|'#'*) continue;; esac
  if ! [[ $repeat =~ ^[1-9][0-9]*$ && $n =~ ^[1-9][0-9]*$ &&
          $per =~ ^[0-9]+$ && $seconds =~ ^[0-9]+$ &&
          $a =~ ^[0-9]+$ && $b =~ ^[0-9]+$ ]]; then
    fail "ir: $row returned malformed helper fields"
    continue
  fi
  expected=$(awk -F '\t' -v wanted="$row" '$1==wanted {print $2 "\t" $3; exit}' tools/ai/selfgate/ir-baseline.tsv)
  expected_n=${expected%%$'\t'*}; expected_old=${expected#*$'\t'}
  if [ "$n" != "$expected_n" ] || [ "$baseline" != "$expected_old" ]; then
    fail "ir: $row helper metadata does not match the baseline table"
    continue
  fi
  if [ -n "$control_table" ]; then
    # The old field still authenticates the harness metadata above. Only
    # the reference cohort changes; iterations, workload and cap do not.
    baseline=$(awk -F '\t' -v wanted="$row" '$1==wanted {print $3; exit}' "$control_table")
  fi
  calculated=$(((b-a)/n))
  if [ "$per" -le 0 ] || [ "$per" != "$calculated" ]; then
    fail "ir: $row helper per-call count does not match a/b/n"
    continue
  fi
  policy=$(awk -F '\t' -v wanted="$row" '$1==wanted {print $4; exit}' tools/ai/selfgate/ir-baseline.tsv)
  if [ -z "$a" ] || [ -z "$b" ] || [ -z "$per" ]; then fail "ir: $row did not run"; continue; fi
  if [ "$baseline" = new ]; then
    if git show "$base:tools/ai/selfgate/ir-baseline.tsv" |
        awk -F '\t' -v wanted="$row" '$1==wanted && $3!="new" { found=1 } END { exit !found }'; then
      fail "ir: $row already has a baseline"
    elif [ "$per" -le 0 ]; then
      fail "ir: $row did not measure positive instructions"
    else
      printf '%s\t%s\t%s\t%s\n' "$row" new "$per" n/a >> "$irtab"
    fi
    continue
  fi
  comparison=$baseline
  if [ -n "$control_table" ]; then
    comparison=$(awk -F '\t' -v wanted="$row" '$1==wanted {print $3; exit}' "$control_table")
  fi
  pct=$(awk -v p="$per" -v q="$comparison" 'BEGIN{printf "%+.2f", (p-q)*100/q}')
  printf '%s\t%s\t%s\t%s\n' "$row" "$comparison" "$per" "$pct" >> "$irtab"
  is_target=0; for t in $targets; do [ "$t" = "$row" ] && is_target=1; done
  if [ $is_target = 1 ]; then
    awk -v p="$per" -v q="$comparison" 'BEGIN{exit !(p < q)}' || fail "ir: target $row did not drop ($per vs $comparison Ir)"
  elif [ -n "$control_table" ] || [ "$policy" != report ]; then
    awk -v p="$per" -v q="$comparison" 'BEGIN{exit !(p <= q*1.003)}' || fail "ir: $row $pct% ($per vs $comparison Ir), limit +0.3%"
  fi
done < "$irraw"
for t in $targets; do grep -q "^$t	" "$irtab" || fail "ir: target $t is not a row in ir-baseline.tsv"; done
note "ir rows: $(awk -F'\t' '{printf "%s %s%% ", $1, $4}' "$irtab")"
if [ -n "${SELFGATE_CONTROL_IR:-}" ]; then
  if [ "$control_sha" != "$(sha256sum "$SELFGATE_CONTROL_IR" | cut -d' ' -f1)" ] ||
     ! python3 tools/ai/selfgate/control-ir.py validate "$SELFGATE_CONTROL_IR" "$base" > "$work/control-rechecked.tsv" ||
     ! cmp -s "$control_table" "$work/control-rechecked.tsv"; then
    fail "ir-control: source, artifacts, inputs or manifest changed during the gate"
  fi
fi

if [ -n "$control" ]; then
  if ! validate_ir_control > "$work/control-after.json" ||
      ! cmp -s "$work/control.json" "$work/control-after.json"; then
    fail "ir control: control samples or pinned artifacts changed during measurement"
  fi
fi

# --- receipt -----------------------------------------------------------------
{
  echo "selfgate-receipt v1"
  echo "status: $status"
  echo "tree: $(git rev-parse HEAD^{tree})"
  echo "commit: $(git rev-parse HEAD)"
  echo "base: $(git rev-parse "$base")"
  echo "targets: ${targets:-none}"
  echo "date: $(date -u +%Y-%m-%dT%H:%MZ)"
  echo "binary-sha256: $(sha256sum target/nelisp | cut -d' ' -f1)"
  echo "dump-sha256: $(sha256sum build/nemacs-runtime.dump | cut -d' ' -f1)"
  printf '%s\n' "${lines[@]}"
  if [ -n "${SELFGATE_CONTROL_IR:-}" ]; then
    echo "ir-control-sha256: $control_sha"
    echo "ir-control-manifest-begin"
    cat "$SELFGATE_CONTROL_IR"
    printf '\n'
    echo "ir-control-manifest-end"
  fi
  if [ -n "$control" ]; then
    echo "ir-control-evidence: $(cat "$work/control.json")"
  fi
  echo "ir-table:"
  sed 's/^/  /' "$irtab"
} > "$receipt"
echo "receipt: $receipt ($status)"
if [ "${SELFGATE_KEEP_WORK:-0}" = 1 ]; then
  echo "evidence: $work"
else
  rm -rf "$work"
fi
[ "$status" = PASS ]
