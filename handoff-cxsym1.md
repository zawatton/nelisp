# cxsym1 handoff

## Current census

Fresh comparison after loading the current C-variable owner: GNU 31.1 has 18,042 names; the runtime has 44,797. Current class totals are 514 missing definitions, 2,490 arity differences, 335 default differences, 4,150 custom or metadata differences, and 2,514 interactive-form differences (10,003 class entries; classes can overlap). Original class baselines were 518, 2,490, 338, 4,392, and 2,514. Sorting C/loadup property-key sets removed 234 ordering-only false positives; loading the current C-variable owner removed four missing-name and eight additional metadata differences. The three default entries removed against baseline came from the source-owner alignment in commit `417fa609e`; the frequent-name excerpt still lists `mode-name`, `max-lisp-eval-depth`, and `buffer-file-coding-system`, so those defaults need a source-loaded focused row or refreshed image to count as fixed.

## Completed commits

- `918d685a3`: census, reasoned ignore rules, comparator, pinned test.
- `417fa609e`: consolidated GNU variable owners and aligned three defaults.

Focused comparison was 36/36; ERT was 115/115; required gates, preflight, and tier-precheck passed on the prior environment. Current C/loadup key, `values`, and `features` rows each pass 1/1; the full census completed with the C-variable owner preloaded. Updated setup uses `/tmp/nelisp-cloud/env`; packaged Valgrind has callgrind but no memcheck (callgrind help works). The initial setup reported that the existing GNU source directory was not empty, but its existing tree contains `src` and `lisp` and Emacs 31.1 runs.

## Next

The `values` fix is source-tested by loading `emacs-c-vars-gnu.el` before the row; it skips special declaration for this C variable, removes any stale runtime marker, and adds its GNU documentation property. The `features` fix follows GNU `src/fns.c` (`Fmake_var_non_special` plus variable docs) and removes the runtime's duplicate `defvar` declarations; its focused row passes after loading the current owners. The bootstrap dump path failed twice with the minimal cause `(void-function nelisp--gb-edit)` during FX provider source replay. The dynamic reader build kept the existing binary, so the full comparison wrapper explicitly loads the Lisp owner instead. Next target the high-use arity candidate `buffer-string`: runtime startup wraps it with around advice, widening arity to `many`; GNU `-Q` has `(0 . 0)`. For each next cause, add a row, run it and focused tests, then commit and push.
