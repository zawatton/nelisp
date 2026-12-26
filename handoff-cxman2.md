# cxman2 handoff

## Progress

- Manual inventory: 101 marked example blocks and 236 definition headings.
- Comparison assertions run serially: 75; equal: 75; fixed in this turn: 0; left: 101 manual forms and 236 documented definitions still need full requested coverage.
- The existing `par-pbuf-kbd-macro` row was 10/12 against the old prebuilt runtime. Loading the current owner definition from `packages/emacs-lib-core/src/emacs-cc-macros-1.el` made it 12/12. The new `par-cxman2-execute-kbd-macro` row is 4/4 with the same source loaded. This is a stale prebuilt runtime difference, not a source change in this turn.
- Handler checks: new `par-cxman2-find-file-name-handler` is 8/8; existing `par-regexp-entry-controls` is 9/9 on a serial rerun. Initial runtime failure could not be reproduced.
- Four concurrent sweeps are invalid evidence: runtime processes sharing the same dump produced load-time errors. Do not count them. Serial row runs pass reliably.

## Tool notes

- `defs-index-rebuild` stalled twice. After restarting the cloud package, `defs-search`, `nested-defun-read`, and `file-read` worked; indexed source inspection is available without another full rebuild.
- Bootstrap requires `HOME=/tmp/nelisp-home` because `/home/agent` is read only. Source `/tmp/nelisp-home/.nelisp-cloud/env` in each shell.

## Next

Generate a per-file runner for the 101 marked manual examples, execute GNU 31.1 first and the runtime serially with per-file timeouts, then record actual mismatches. Continue definition coverage by chapter. For each reproducible difference, isolate a minimal row, read the GNU implementation and runtime owner, change the owner, verify the row, and push the fix separately.
