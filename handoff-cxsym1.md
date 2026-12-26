# cxsym1 handoff

## Current census

Fresh comparison: GNU 31.1 has 18,042 names; the runtime has 44,790. Census class totals are 518 missing definitions, 2,490 arity differences, 335 default differences, 4,392 custom or metadata differences, and 2,514 interactive-form differences (10,249 class entries; classes can overlap). The baseline was 518, 2,490, 338, 4,392, and 2,514 respectively. The three default entries removed against baseline come from the source-owner alignment in commit `417fa609e`; the current census still shows `mode-name`, `max-lisp-eval-depth`, and `buffer-file-coding-system` in the frequent-name excerpt, so confirm with a targeted row before treating those names as fixed.

## Completed commits

- `918d685a3`: census, reasoned ignore rules, comparator, pinned test.
- `417fa609e`: consolidated GNU variable owners and aligned three defaults.

Focused comparison was 36/36; ERT was 115/115; required gates, preflight, and tier-precheck passed on the prior environment. Full runtime census dump generation completed in the current environment. Updated setup uses `/tmp/nelisp-cloud/env`; the packaged Valgrind launcher currently fails because its `memcheck` tool is missing. The initial new setup also reported that the existing GNU source directory was not empty, but its existing tree contains `src` and `lisp` and Emacs 31.1 runs.

## Next

Take a current, targeted custom-metadata mismatch that traces to one runtime owner. The broad custom-data count includes widespread `special-variable-p` differences; small example: GNU returns nil and runtime returns t for `(special-variable-p 'null)`. GNU's `src/eval.c` checks the symbol's `declared_special` flag. The runtime function cell is a subr, so locate its native owner before attempting a fix; do not patch the unused Lisp fallback as a substitute. Add a comparison row for the selected cause, run it and the focused tests, then commit and push.
