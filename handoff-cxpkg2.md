# cxpkg2 handoff

## Progress

- Packages pinned and fetched: 14/14. Production files compiled in GNU/runtime: 151/151 files pass in each.
- Package feature loads: 13/14 pass in both; Helm passes after adding pinned `async` v2.0 (`93be69563f6f`).
- Company test cases: GNU passes 130; runtime passed 117 before the fix and 125 after it. One fixed cause, committed as `e8f60ec2a` and pushed.
- Comparison rows: `par-cxpkg2-time-to-seconds` passes; propertized-string and vertical-motion rows capture two remaining differences.
- Company runtime misses among GNU-pass tests: four from source-reader `#(...)` property loss, one from headless visual wrapping.
- Test counts still not established for Flycheck Buttercup and LSP mode. Flycheck's direct per-file run did not reproduce its GNU package runner; LSP helper import lacks `f`.

## Next

1. Decide the reader design for `#("text" START END PLIST ...)`. GNU `src/lread.c:string_props_from_rev_list` applies each range with `Fset_text_properties`; NeLisp's `nelisp_reader_p_parse_propertized_string_w` deliberately returns only the string. Correct support needs a Lisp-side post-read step or an approved native object mutation path. Keep package code untouched.
2. Decide the display owner for noninteractive `vertical-motion`. GNU `src/indent.c:vmotion` calls `compute_motion` with window geometry; the current runtime path advances physical lines. The attempted Lisp helper did not affect the active runtime primitive, so route the runtime to the Lisp implementation or implement the display-row step at the active owner.
3. Finish GNU test setup for Flycheck and LSP, then run the pinned package tests per file with timeouts. Current test count evidence is only complete for Company and Helm.

Numbers: 14 packages compared; 14 compile results equal; 13 initial loads equal, 14 after Helm's dependency; 1 runtime cause fixed; 2 runtime causes remain with comparison rows; test setup remains for 2 packages.
