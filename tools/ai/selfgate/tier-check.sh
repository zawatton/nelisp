#!/bin/bash
# Compare TSVs, or collect both live maps: tier-check.sh PREV_PIN CANDIDATE_TREE.
# A TSV/directory pair compares a live runtime with a committed map.
# Evidence stays in .lane-tmp/tier.*. Each runtime is bounded to <1 minute.
# This checks installed providers. It does not count bytecode-to-subr tree
# fallbacks: the profiler's last-engine times cannot supply those counts.
# Per-function rule: a base function may not get a slower tier (DEMOTION).
# Byte code to FX (FXFALL) is a finding too: the cell holds the source closure
# again and small functions run slower.  It happens to the package callees of a
# newly pinned function (2026-12-24: 22 window accessors, cursor rows +2.7%);
# give them a pin of their own in compall-baked-pin.txt.
# New-function rule (NEWSLOW): the live map carries no call graph, so the
# simple rule is used: a function absent from the base map whose tier is fx
# or tree (alias/macro wrappers and autoload stubs excluded) is a finding
# unless tier-allow.txt lists it with a reason.  New bytecode functions are
# the normal tier of package code (58 of them in r166) and are not findings. A new native/subr
# function is fine. tier-precheck.py is the caller-aware static companion
# (new callee under a native/subr/bytecode caller, before any build).
set -euo pipefail
ulimit -v 8388608
export LC_ALL=C
here=$(cd -- "$(dirname -- "$0")" && pwd)
[ "$#" = 2 ] || { echo "usage: $0 BASE_TSV_OR_PIN CANDIDATE_TSV_OR_TREE" >&2; exit 2; }
mkdir -p "$here/../../../.lane-tmp"
work=$(mktemp -d "$here/../../../.lane-tmp/tier.XXXXXX")
export TMPDIR=$work
cpus=${SELFGATE_CPUS:-1,2}
cpu=${cpus%%[,-]*}
case "$cpu" in
  0|1|2|3|4|5|6|7|8|10|12|13|14|15|16|17|18|19|20|21|22|23|31) ;;
  *) echo 'tier: FAIL select a CPU among 0-8, 10, 12-14, 15-23, 31' >&2; exit 2 ;;
esac
# The snapshot records the normal speed-line configuration only.
if [ "${NELISP_FX_DISABLE:-0}" != 0 ] || [ -n "${NELISP_FX_RANGE:-}" ]; then
  echo 'tier: FAIL FX disable/range overrides invalidate the normal-tier snapshot' >&2
  exit 2
fi
collect() {
  local input=$1 tag=$2 root started=$SECONDS
  if [ -d "$input" ]; then
    root=$(cd -- "$input" && pwd)
    [ -x "$root/target/nelisp" ] && [ -s "$root/build/nemacs-runtime.dump" ] || {
      echo "tier: FAIL missing binary/dump in $root" >&2; return 1;
    }
    printf '%s\n' "$root" > "$work/$tag.root"
    sha256sum "$root/target/nelisp" "$root/build/nemacs-runtime.dump" > "$work/$tag.sha256"
    if ! (cd "$root" && NELISP_HOME="$root" taskset -c "$cpu" timeout --kill-after=2s 55 \
        target/nelisp --cold-load-from build/nemacs-runtime.dump \
        --load "$here/tier-map.el" </dev/null) > "$work/$tag.tsv" 2> "$work/$tag.err"; then
      echo "tier: FAIL $tag map collection (see $work/$tag.err)" >&2
      cat "$work/$tag.err" >&2
      return 1
    fi
    if [ -s "$work/$tag.err" ]; then
      echo "tier: FAIL unexpected stderr collecting $tag" >&2
      cat "$work/$tag.err" >&2
      return 1
    fi
    printf '%s\n' "$((SECONDS-started))" > "$work/$tag.seconds"
  else
    cp -- "$input" "$work/$tag.tsv"
  fi
}
collect "$1" base
collect "$2" candidate
printf 'tier evidence: %s\n' "$work"
python3 - "$work/base.tsv" "$work/candidate.tsv" "$here/tier-allow.txt" <<'PY' 2>&1 | tee "$work/check.log"
import re
import sys
from pathlib import Path

HEADER = '# tier-map-v1; phase=buffer-warm-v1; name\ttier\tprovider'
TIERS = {'subr', 'native', 'fx', 'bytecode', 'tree', 'autoload', 'missing', 'cycle'}
FAST = {'subr', 'native', 'fx'}
RANK = dict(subr=4, native=4, fx=3, bytecode=2, tree=1, autoload=0, missing=0, cycle=0)

def read_map(path):
    lines = Path(path).read_text().splitlines()
    if not lines or lines[0] != HEADER or not re.fullmatch(r'# complete rows=[1-9][0-9]*', lines[-1]):
        raise ValueError(f'{path}: missing version/header/completion marker')
    rows = {}
    previous = None
    for line in lines[1:-1]:
        fields = line.split('\t')
        if len(fields) != 3 or not all(fields):
            raise ValueError(f'{path}: malformed row {line!r}')
        name, tier, provider = fields
        parts = tier.split(':')
        if parts[-1] not in TIERS or parts[:-1] not in ([], ['alias'], ['macro'], ['alias', 'macro']):
            raise ValueError(f'{path}: invalid tier {tier!r}')
        if previous is not None and name <= previous:
            raise ValueError(f'{path}: duplicate/unsorted name {name!r}')
        previous = name
        rows[name] = (parts[-1], tier, provider)
    if len(rows) != int(lines[-1].split('=')[1]):
        raise ValueError(f'{path}: incomplete row count')
    return rows

def read_allow(path):
    allowed = {}
    for line in Path(path).read_text().splitlines():
        if not line or line.startswith('#'):
            continue
        fields = line.split('\t')
        if len(fields) != 2 or not fields[0] or not fields[1].strip() or fields[0] in allowed:
            raise ValueError(f'{path}: expected unique exact name<TAB>reason')
        allowed[fields[0]] = fields[1]
    return allowed

try:
    base, candidate = map(read_map, sys.argv[1:3])
    allowed = read_allow(sys.argv[3])
except (OSError, UnicodeError, ValueError) as error:
    print(f'tier: FAIL {error}', file=sys.stderr)
    sys.exit(1)

findings = promotions = exceptions = 0
for name, (old, old_label, provider) in base.items():
    new, new_label, new_provider = candidate.get(name, ('missing', 'missing', '-'))
    fxfall = old == 'bytecode' and new == 'fx'
    demotion = RANK[new] < RANK[old] or fxfall
    if demotion:
        message = f'{name}\t{old_label} -> {new_label}\t{provider} -> {new_provider}'
        if name in allowed:
            exceptions += 1
            print(f'ALLOW\t{message}\t{allowed[name]}')
        else:
            findings += 1
            print(('FXFALL' if fxfall else 'DEMOTION') + f'\t{message}')
    elif RANK[new] > RANK[old]:
        promotions += 1
        print(f'PROMOTION\t{name}\t{old_label} -> {new_label}')
SLOW_NEW = {'fx', 'tree'}
for name in sorted(candidate.keys() - base.keys()):
    tier, label, provider = candidate[name]
    if tier in FAST:
        promotions += 1
        print(f'PROMOTION\t{name}\tmissing -> {label}')
    if tier in SLOW_NEW and 'macro' not in label.split(':'):
        message = f'{name}\tmissing -> {label}\t{provider}'
        if name in allowed:
            exceptions += 1
            print(f'ALLOW\t{message}\t{allowed[name]}')
        else:
            findings += 1
            print(f'NEWSLOW\t{message}')
print(f'GATE-COUNT checked={len(base)} findings={findings} promotions={promotions} allowed={exceptions}')
print('tier: ' + ('FAIL' if findings else 'PASS'))
sys.exit(bool(findings))
PY
