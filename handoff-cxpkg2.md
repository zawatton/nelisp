# cloud/cxpkg2 handoff

## Status

- Compared 24 pinned packages: the original 14 plus 10 added suites. No third-party source is checked into this repository. All 24 production sets byte-compile without GNU/runtime errors. `magit-section` is the one load/test setup failure; its GNU runner errors on `magit-auto-revert-mode`, so it contributes zero GNU-passing test cases.
- Current completed added-suite counts: compat 222/204, markdown-mode 536/466, yasnippet 82/36, ht 41/41, avy 2/2, rainbow-delimiters 24/14, which-key 8/8, transient 10/10, and f 134/134 after its fix. These nine have 1,059 GNU passes; 915 runtime passes in the completed baseline sweep.
- 207 cases matched in the completed baseline rows for lsp-mode (9), helm (3), f (134), ht (41), avy (2), which-key (8), and transient (10). Company had 130 GNU passes and 125 runtime passes before the current source rebuild.
- Fixed seven runtime causes: `rename-file` directory targets (two f cases), primitive-function metadata, `#(...)` properties in `read-from-string`, headless wrapped `vertical-motion`, the `time-to-seconds` alias, the process-region temp path, and file-load parsing of `#(...)` property literals. The new load row passes with the reader and loader definitions overlaid; it captures a Company test failure class.
- The compatible prebuilt pair’s latest no-source sweep across Company, Compat, Markdown, and YASnippet is 970 GNU-passing tests / 823 runtime passes. With the process-region source overlay, Markdown is 468/536, for 825 runtime passes in the four packages. The prior nine-added-package baseline remains 1,059 GNU / 915 runtime passes.
- Reproduced `eq` identity mismatch for NaN: GNU prints nil for `(eq 0.0e+NaN 0.0e+NaN)`, runtime prints t. Row `par-cxpkg2-float-eq` captures it. The fast native `eq` path currently equates identical float words; fixing it needs a float identity representation decision because equal-valued boxed floats can lose whether they were separately allocated. No package code was changed.
- Callgrind completed GNU/runtime counts for all 24 packages. The largest load-time ratios were Helm 643/118 ms, Markdown 504/107 ms, and YASnippet 592/143 ms. Their hot paths point to runtime reader escape/string handling and evaluator call dispatch. Counts and load timings are in `docs/packages/cxpkg2.md`.
- The clean standard build’s target is incompatible with the prebuilt `build/nemacs-runtime.dump`; rerunning the required `codex-start.sh` restored a compatible target/dump pair. On that pair, the propertized-string row passes, time-to-seconds and vertical-motion pass with their source overlays, and the float-eq row reproduces the NaN mismatch. Do not count package tests from the mismatched clean-build image.
- Counts: 24 package pins compared; 1,059 GNU / 915 runtime baseline cases across nine added suites; 207 exact matches in LSP, Helm, f, ht, avy, which-key, and transient; seven causes fixed. The latest four-package no-source sweep was 970 GNU / 823 runtime; process-region overlay evidence moved Markdown to 468 and aggregate runtime passes to 825. A Company sweep with reader, loader, and time overlays was stopped after its core suite process hung for more than an hour; six earlier files completed, so this sweep is not counted. The new loader row passes with reader/loader source overlays.

## Left / next

1. Retry Company core with a strict external per-file timeout and isolate the property-literal cases; six completed files from the abandoned overlay run are not included in aggregate counts.
2. Fix Markdown fill semantics; the 50 font-lock tests pass alone but fail after filling tests in the complete package suite. Isolate the two fill-case and three live-preview causes.
3. Address the float NaN identity mismatch and Compat/YASnippet failures.
4. Finish Magit-section and Flycheck GNU test setup, then recount all packages and run final gates, preflight, and tier-precheck. The additional package count and load/instruction census are still open.

## anvil

- Helped: `nested-defun-read` found the time alias, process-region owner, and GNU `arithcompare`; `file-read` inspected source and tests; `file-replace-string` edited Lisp; `nested-parens-check` verified the changed source. Source-overlay `run-par-dump-rows.py` validated the process-region row.
- Failed or misled: `defs-index-rebuild` stayed empty; the first C-aware `nested-defun-read` patch/test still fails because its nested file syntax context is wrong, and must be corrected before writing the anvil patch; `nested-defun-read` could not parse GNU C `arithcompare`; multiline `file-replace-string` attempts initially missed or changed the first match and were corrected; the combined Markdown selector took several minutes. The clean standalone target rejected the setup dump, but rerunning `codex-start.sh` restored the matching prebuilt pair.
- Useful additions/options: C-function-aware nested reads; package runner setup that mirrors GNU startup; build metadata linking each runtime target to its matching dump. The existing `file-read-regexp` patch remains useful.
