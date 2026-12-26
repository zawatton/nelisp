# cxsym1 handoff

## Current census

Fresh comparison: GNU 31.1 has 18,042 names; the runtime has 44,790. Current class totals are 518 missing definitions, 2,490 arity differences, 335 default differences, 4,158 custom or metadata differences, and 2,514 interactive-form differences (10,015 class entries; classes can overlap). The original class baselines were 518, 2,490, 338, 4,392, and 2,514. Sorting C/loadup property-key sets removed 234 ordering-only false positives. The three default entries removed against baseline came from the source-owner alignment in commit `417fa609e`; the frequent-name excerpt still lists `mode-name`, `max-lisp-eval-depth`, and `buffer-file-coding-system`, so the prebuilt runtime needs a fresh build before those fixes count in the full census.

## Completed commits

- `918d685a3`: census, reasoned ignore rules, comparator, pinned test.
- `417fa609e`: consolidated GNU variable owners and aligned three defaults.

Focused comparison was 36/36; ERT was 115/115; required gates, preflight, and tier-precheck passed on the prior environment. Current focused C/loadup key row passes 1/1, and the full fresh census completed. Updated setup uses `/tmp/nelisp-cloud/env`; packaged Valgrind has callgrind but no memcheck (callgrind help works). The initial setup also reported that the existing GNU source directory was not empty, but its existing tree contains `src` and `lisp` and Emacs 31.1 runs.

## Next

Take a current, targeted runtime mismatch next. The broad custom-data count includes `special-variable-p`; GNU `src/eval.c` checks the symbol's `declared_special` flag. `null` is a runtime polyfill in `emacs-fns.el`; `values` is registered by `emacs-c-vars-gnu.el` through `internal--define-uninitialized-variable`, although GNU says it is bound and not special. Trace the C-variable owner before editing. The highest-use arity candidate is `buffer-string`: runtime startup wraps it with around advice, widening arity to `many`; GNU `-Q` has `(0 . 0)`. Add a comparison row for the selected cause, run it and focused tests, then commit and push.
