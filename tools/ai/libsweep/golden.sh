#!/bin/sh
# golden.sh NAME... --- write test/NAME.gnu from what GNU prints for test/NAME.el.
set -eu
cd "$(dirname "$0")/../../.."
for name; do
  : > "test/$name.gnu"
  python3 tools/ai/selfgate/run-par-dump-rows.py --gnu --tag g --root . --binary "$(command -v emacs)" \
    --row "$name" --evidence "${TMPDIR:-/tmp}/golden" >/dev/null
  python3 - "$name" "${TMPDIR:-/tmp}/golden/g/summary.json" <<'PY'
import json, sys
row = json.load(open(sys.argv[2]))[sys.argv[1]]
assert row['completed'] and row['exit'] == 0, row
open('test/%s.gnu' % sys.argv[1], 'w').write('\n'.join(row['actual']) + '\n')
PY
done
