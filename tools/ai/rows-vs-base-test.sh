#!/bin/bash
# Test of rows-vs-base.sh with a stand-in runner: only rows whose state differs are printed, and a difference that
# does not show again is dropped.
set -uo pipefail
here=$(cd "$(dirname "$0")" && pwd)
t=$(mktemp -d)
trap 'find "$t" -delete' EXIT
touch "$t/bin" "$t/dump"
cat > "$t/runner.py" <<'P'
import os, sys
args = sys.argv
tag, row = args[args.index('--tag') + 1], args[args.index('--row') + 1]
side = tag.split('-', 1)[0]
match = {'par-same-fail': False, 'par-new': side == 'base', 'par-fixed': side == 'tree'}.get(row, True)
if row == 'par-flaky' and side == 'tree':
    mark = os.path.join(os.path.dirname(args[0]), 'flaky')
    match = os.path.exists(mark)
    open(mark, 'w').close()
if row == 'par-crash' and side == 'tree':
    sys.exit(1)
print(f'{row}: exit=0 complete=True rows=1/1 match={match} elapsed=0.00s')
P
got=$(ROWS_RUNNER=$t/runner.py "$here/rows-vs-base.sh" -b "$t/bin" -d "$t/dump" -B "$t/bin" -D "$t/dump" -o "$t/out" \
        par-ok par-same-fail par-new par-fixed par-flaky par-crash)
rc=$?
want='par-new base=pass tree=fail
par-fixed base=fail tree=pass
par-crash base=pass tree=error
rows-vs-base: 6 rows, 3 differ'
if [ "$got" = "$want" ] && [ $rc = 1 ]; then echo "rows-vs-base-test: PASS"; exit 0; fi
echo "rows-vs-base-test: FAIL (exit $rc)"; echo "$got"; exit 1
