# Handoff: cxspeed4

- Branch: `cloud/cxspeed4`; last census commit `3736073ea`, new source work pending.
- Census: 138 / 138 shapes compared across 23 operations; 6 rows at or below GNU. Two runtime optimizations are implemented: ASCII case conversion and query-replace search. Local wall time fell from 0.052 s to 0.049 s for 8 x 10,000-byte `upcase-region` calls, and from 0.008 s to 0.003 s for query-replacing 100 matches across 10,000 lines. The Callgrind table is the before baseline; post-change instruction counts remain unmeasured. 132 census rows remain above GNU or need a fresh post-change count.
- Current next step: restore a working Callgrind installation, profile both changed paths and compare the before/after table; then take the largest remaining measured group (query-replace / sort-subr).

## Current change

`emacs-cc-case--region` now maps ASCII characters directly with `upcase` / `downcase` when the standard case table is active. It avoids allocating and recasing one-character strings for unchanged ASCII. Non-ASCII and custom case tables retain the old path. Comparison row `par-upcase-region-fast` covers short, long, and multibyte text in one-line and 10,000-line buffers, plus invalid-range and read-only errors. GNU golden and runtime row both pass.

## Attempts and next steps

- Upcase comparison: `run-par-dump-rows.py --row par-upcase-region-fast --load-source packages/emacs-lib-core/src/emacs-cc-case-region-1.el`: 26/26 rows, match. This also covers `upcase-initials-region`.
- `case-table-test.el`: 5 ERT tests, 0 unexpected. `emacs-replace-test.el`: 20 ERT tests, 0 unexpected.
- `anvil-golden --check`: matches, 1808 bytes. `anvil-affected`: one direct affected test row.
- Callgrind attempt 1: `native-profile.py` could not find `valgrind`. Retried with `/tmp/cxspeed4-vg/usr/bin` from the earlier extraction; that package lacks the callgrind tool (`failed to start tool 'callgrind'`). The prescribed setup was rerun and still did not provide `valgrind` or `perf`. Keep the optimization; remeasure once instrumentation is present.
- A previous `kill-line` advice experiment failed twice (`void-function nelisp--gb-edit`, then `void-function nelisp--gb-edit` / runtime exit -11); it was removed along with its comparison row. The fallback `kill-line` Lisp definition is not the active owner in the standard dump. Take another active command after the upcase profile; do not count this experiment as a fix.

## anvil

- Used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `anvil-golden`, `anvil-affected`, and `ert-run-distilled`.
- Initial `anvil-call` invocations failed because the shell had a non-writable `/home/agent` and did not resolve the selected Emacs. Working invocation sets `HOME=/tmp/nelisp-home` and `ANVIL_EMACS=/tmp/nelisp-cloud/bin/emacs`.
- `anvil-ert-compare` is absent from this installation. An earlier run in the develop checkout misleadingly returned “0 differing tests (0 compared)”; patch `anvil-patch/0001-ert-compare-empty-selection.patch` makes that case a nonzero explicit error and adds a test. Its test passed in that checkout.
- Query-replace comparison: `par-query-replace-search` covers literal and regexp searches over short, long, multibyte, and 10,000-line buffers, plus invalid-regexp and no-op cases; 14/14 rows match GNU. `anvil-golden --check` matches. The same source file is loaded on both GNU and runtime so the comparison exercises the changed engine on each side.
- Query-replace GNU source uses `perform-replace` / buffer search (`lisp/replace.el:425+`). Runtime evidence: `emacs-query-replace--search` previously copied the whole accessible buffer for each next match; the census long/10,000-line query-replace rows are 160x GNU. The private engine now calls `re-search-forward` and avoids that repeated full-buffer copy. This is a general search-path replacement, with existing runtime regressions plus the comparison row.
- No other anvil patches written.
