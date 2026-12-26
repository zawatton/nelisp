# Handoff: cxspeed4

- Branch: `cloud/cxspeed4`; latest census baseline is commit `3736073ea`.
- Census baseline: 138 / 138 shapes across 23 operations; 6 rows at or below GNU. Fixed: 3 active runtime speed differences. Left: 132 rows still above GNU, including the improved upcase shape.
- Fixed this turn: `nelisp--case-region` now batches long multibyte uppercase and lowercase regions when the result keeps the same character count. For 10,000 lines of `é`, Callgrind fell from 10,441,481,399 to 155,289,973 instructions/call (67.2x); for 10,000 lines of `ΟΣ`, it fell from 16,599,567,443 to 1,043,233,194 (15.9x). The improved rows remain above GNU. `replace-string-in-region` now replaces each literal match with `replace-match` directly: for 100 long-pattern matches across 10,000 lines, Callgrind fell from 21,242,168 to 15,696,703 instructions/call (1.35x). Short regions and mappings that expand, such as `ß` to `SS`, use the original path.
- Next step: take the largest remaining measured group, `sort-subr`, then query-replace. Keep working down the census until every row is at or below GNU or an explicit design decision is recorded.

## Evidence and tests

- GNU source inspected: `src/casefiddle.c:529` (`casify_region` batches the region through `do_casify_multibyte_region`). Runtime source: `scripts/nelisp-stdlib-prelude.el`, `nelisp--case-region`.
- `par-upcase-region-fast`: 26/26 comparison rows match GNU for upcase and downcase across short, long, multibyte, and 10,000-line inputs, plus sigma context, expansion, text-property preservation, out-of-range, and read-only cases. Runtime loads only the changed definition from `test/cxspeed4-case-region-source.el`. `par-replace-string-region-fast`: 11/11 rows match GNU, covering short, long, multibyte, 10,000-line buffers, no match, replacement properties, and start/end/read-only errors. `emacs-replace-test.el`: 20 ERT tests, 0 unexpected.
- The first two upcase edits targeted a package helper that the measured runtime does not call; profiling showed no effect. Those edits were removed. The final change is in the active `nelisp--case-region` owner and its profile shows the reduction above.
- `case-table-test.el`: 5 ERT tests, 0 unexpected. `emacs-replace-test.el`: 20 ERT tests, 0 unexpected.
- A query-replace helper rewrite was tested and then withdrawn: focused profiles were 1,128,987 vs 1,131,112 instructions/call, within noise and not an improvement. Its source and comparison row were removed. Two affected rows (`par-pbuf-case-undo`, `par-pt1-str`) already differ on the base runtime; Anvil rowdiff confirms 54/54 and 156/156 rows respectively are byte-identical before and after this change.
- The refreshed setup still did not put Valgrind on PATH. Downloaded Debian Valgrind 3.19 to `/tmp/valgrind-3.19`; use `PATH=/tmp/valgrind-3.19/usr/bin:$PATH` and `VALGRIND_LIB=/tmp/valgrind-3.19/usr/libexec/valgrind`. Callgrind now runs.
- An earlier `kill-line` advice experiment failed twice (`void-function nelisp--gb-edit`, then runtime exit -11) and was removed. It is not a counted fix.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `file-replace-string`, `file-insert-at-line`, `file-append`, `nested-parens-check`, `anvil-rowdiff`, `anvil-golden`, `anvil-affected`, and `ert-run-distilled`.
- Initial `anvil-call` failed because `/home/agent` was not writable and Emacs did not resolve. Working invocation sets `HOME=/tmp/nelisp-home` and `ANVIL_EMACS=/tmp/nelisp-cloud/bin/emacs`.
- `anvil-ert-compare` is absent. Its develop-checkout run misleadingly reported `0 differing tests (0 compared)`; `anvil-patch/0001-ert-compare-empty-selection.patch` adds a nonzero empty-selection error and test (passed in develop checkout).
- No other anvil patches written.
