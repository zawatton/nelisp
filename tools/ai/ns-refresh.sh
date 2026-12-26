#!/bin/bash
# ns-refresh.sh: after an edit to a definition of an already accepted name collision, refresh its digest in
# scripts/nl-ns-accepted.el and tools/ns-inventory-baseline.txt together and print the old and new digest.  It writes
# nothing and exits 1 when a collision appeared, went or changed its files.
set -uo pipefail
ulimit -v 8388608
cd "$(dirname "$0")/../.." || exit 2
exec "${EMACS:-emacs}" --batch -Q -L packages/nl-prelude/src -L packages/nl-condition/src -L packages/nl-ns/src \
  -l tools/ai/ns-refresh.el -f ns-refresh-run
