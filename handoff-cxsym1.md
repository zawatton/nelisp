# cxsym1 handoff

## Current census

Fresh comparison with the current source-owner preloader: GNU 31.1 has 18,042 names; the runtime has 44,798. Current class totals are 514 missing definitions, 2,489 arity differences, 330 default differences, 4,149 custom or metadata differences, and 2,514 interactive-form differences (9,996 class entries; classes can overlap). Original class baselines were 518, 2,490, 338, 4,392, and 2,514. Sorting C/loadup property-key sets removed 234 ordering-only false positives; owner loading removed four missing-name and eight metadata differences, and the `buffer-string` owner fix removed one arity difference. The defaults row verifies `mode-name=nil`, `max-lisp-eval-depth=1600`, `buffer-file-coding-system=utf-8-unix`, and `resize-mini-windows=grow-only` from current owners. Loading broad mode and file I/O owners in the full census introduced three arity and two interactive differences, so the preloader evaluates only the corrected owner forms. Three optional UI or mode defaults are excluded with explicit build-feature reasons. The `null` row verifies interpreted, evaluated, and byte-compiled calls without a variable cell; metadata cleanup lowered this class by one.

## Completed commits

- `918d685a3`: census, reasoned ignore rules, comparator, pinned test.
- `417fa609e`: consolidated GNU variable owners and aligned three defaults.
- `ca27928a2`: aligned `buffer-string` arity and property behavior.
- `e45b5bafb`: verified defaults after loading their owners.
- `9b7cd7b5d`: aligned `null`'s function-only C-subr metadata in the runtime owner.
- Pending: synchronize source-owner defaults and exclude optional clipboard, toolbar, and mode-list values.

Focused comparison was 36/36; ERT was 115/115; required gates, preflight, and tier-precheck passed on the prior environment. Current C/loadup key, `values`, `features`, and `buffer-string` rows each pass 1/1; the full census completed with current owners preloaded. Updated setup uses `/tmp/nelisp-cloud/env`; packaged Valgrind has callgrind but no memcheck (callgrind help works). The initial setup reported that the existing GNU source directory was not empty, but its existing tree contains `src` and `lisp` and Emacs 31.1 runs.

## Next

The `values` and `features` fixes are source-tested by loading current owners before each row. The `buffer-string` fix removes around advice, moves sidecar-property copying into the existing source owner, and uses the saved native substring primitive; its row checks `(0 . 0)` and a copied text property. The defaults row verifies source-owner settings without loading broad mode and file I/O owners in the census process. The bootstrap dump path failed twice with `(void-function nelisp--gb-edit)` during FX provider source replay; the dynamic reader build kept the existing binary, so the comparison wrapper loads selected owners. `null` is GNU `src/data.c`'s one-argument C subr with no variable cell; owner cleanup removes the polyfill cell and its special/documentation metadata. Next target: inspect the remaining 330 defaults and highest-usage wrong arities; `princ` and `throw` are initial candidates.
