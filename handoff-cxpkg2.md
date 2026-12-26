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

- Validation update: `make -s unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory` passed; tier-precheck passed (`callees checked=0`). Full preflight had one timing-sensitive `bench-aot-tco` miss; isolated retry passed (1.058x against 0.95x threshold).
- Flycheck per-file Buttercup runs use GNU batch, but this checkout yields failing specs under the selected dependency setup; these are not counted as GNU-passing tests. Resolve via the package runner and its intended dependency versions before treating runtime outcomes as differences.

- LSP test work: pinned `f` v0.20.0 (`de6d4d40ddc8`), `s` 1.13.0 (`4d7d83122850`), and `dash` 2.19.1 peeled commit (`39d067b9fbb2`). The pinned per-file sweep now has 9 GNU-passing LSP tests and all 9 pass in the runtime; no server was started.
- Flycheck attempt failed repeatedly under GNU itself. Minimal reproduction: package checker file `test/specs/test-global-mode.el` yields 12 failed Buttercup specs; first error is a Buttercup `cl-every` assertion in wrapper validation. Language specs also cancel when optional checkers are absent. These are not runtime mismatches; package test runner / dependency baseline needs resolving.
- Latest totals: 14 package releases compared; all 151 production files compile in both; 13 initial loads match and all 14 load when Helm has pinned `async`; GNU-passing counts established for Company (130), Helm (3), and LSP (9), with runtime counts 125, 3, and 9. One runtime cause fixed. Two causes remain, each with a comparison row and owner/design decision recorded above. Flycheck tests remain uncounted.

- Final validation rerun after the current changes: `unsafe-inventory`, `ns-gate`, `lisp-byte-compile`, `emacs-compat`, `reader-surface-audit`, `native-inventory`, `ns-inventory`, full `preflight.sh`, and `tier-precheck` all passed.

## anvil

Tools used: `defs-index-rebuild`, `defs-index-status`, `file-outline`, `file-read`, and `nested-defun-read`. Direct Lisp definition reads work. `defs-index-rebuild` stayed at `starting` with 0 files for over two minutes in this environment, so indexed search is unavailable. I proceeded with file outlines and direct nested definition reads; the stalled index made source searching unavailable, so a small read-regexp tool patch was added.

- Added `anvil-patch/file-read-regexp-tool.patch` against the `develop` checkout. It exposes Anvil's existing per-file regexp reader and includes an ERT test; applying the patch on a fresh checkout and running that test passed 1/1. This saves repeated manual file-range searches while the index worker is stalled.
\n\n## Follow-up on cloud/cxpkg2\n\n- Added ten pinned packages with source outside the repository: magit-section, compat, f, ht, yasnippet, markdown-mode, avy, rainbow-delimiters, which-key, and popup. The harness now finds root-level suite files, adds package entry subdirectories and test subdirectories to load paths, filters a requested package set before fetch, and preserves test names containing punctuation. An Avy filter run passed 2 GNU tests and 2 runtime tests; HT passed 41/41 after the selector fix.\n- Running the full compile/load/test sweep for those ten. Current partial results: markdown-mode 536 GNU pass / 466 runtime pass; yasnippet 82 / 36; compat 223 GNU passes but runtime timed out in the 90-second sweep; Magit test entry lacks the pinned `llama` dependency; `f` test setup lacks `undercover` and initializes its path only through `f-init.el`. Rainbow-delimiters previously yielded 24/14; which-key 8/8. Fixes are not yet complete.\n- Next: finish the sweep; repair the harness setup for suites with declared test initializers/dependencies; group markdown-mode and yasnippet runtime failures by primitive; record confirmed runtime causes with par rows and rerun them. Load-time and instruction-count comparisons for all packages remain outstanding.\n