# cxsym1 handoff

## Current census

Fresh comparison with the stable source preloader: GNU 31.1 has 18,042 names; the runtime has 44,798. Current class totals are 514 missing definitions, 2,489 arity differences, 336 default differences, 4,150 custom or metadata differences, and 2,514 interactive-form differences (10,003 class entries; classes can overlap). Original class baselines were 518, 2,490, 338, 4,392, and 2,514. Sorting C/loadup property-key sets removed 234 ordering-only false positives; owner loading removed four missing-name and eight additional metadata differences, and the `buffer-string` owner fix removed one arity difference. The focused defaults row now confirms `mode-name=nil`, `max-lisp-eval-depth=1600`, and `buffer-file-coding-system=utf-8-unix` after loading their owners. Loading the broad mode and file I/O owners in the full census also introduced three arity and two interactive differences, so the full census preloader stays narrow and these defaults are covered by the targeted row.

## Completed commits

- `918d685a3`: census, reasoned ignore rules, comparator, pinned test.
- `417fa609e`: consolidated GNU variable owners and aligned three defaults.

Focused comparison was 36/36; ERT was 115/115; required gates, preflight, and tier-precheck passed on the prior environment. Current C/loadup key, `values`, `features`, and `buffer-string` rows each pass 1/1; the full census completed with current owners preloaded. Updated setup uses `/tmp/nelisp-cloud/env`; packaged Valgrind has callgrind but no memcheck (callgrind help works). The initial setup reported that the existing GNU source directory was not empty, but its existing tree contains `src` and `lisp` and Emacs 31.1 runs.

## Next

The `values` and `features` fixes are source-tested by loading current owners before each row. The `buffer-string` fix removes around advice, moves sidecar-property copying into the existing source owner, and uses the saved native substring primitive; its row checks `(0 . 0)` and a copied text property. The default row verifies the earlier mode and file I/O owner fixes without loading those broad owners in the census process. The bootstrap dump path failed twice with `(void-function nelisp--gb-edit)` during FX provider source replay; the dynamic reader build kept the existing binary, so the comparison wrapper loads selected owners. Next target `null`: GNU `src/data.c` defines it as a one-argument C function with no value cell; runtime `emacs-fns.el` adds a nil variable polyfill. Test whether removing that workaround preserves compiled and interpreted calls, then remove the extra variable metadata if it does.
