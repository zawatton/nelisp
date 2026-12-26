# cloud/cxpkg2 handoff

## Status

- Compared 24 pinned packages: the original 14 plus 10 added suites. No third-party source is checked into this repository. All 24 production sets byte-compile without GNU/runtime errors. `magit-section` is the one load/test setup failure; its GNU runner errors on `magit-auto-revert-mode`, so it contributes zero GNU-passing test cases.
- Current completed added-suite counts: compat 222/204, markdown-mode 536/466, yasnippet 82/36, ht 41/41, avy 2/2, rainbow-delimiters 24/14, which-key 8/8, transient 10/10, and f 134/134 after its fix. These nine have 1,059 GNU passes; 915 runtime passes in the completed baseline sweep.
- 207 cases matched in the completed baseline rows for lsp-mode (9), helm (3), f (134), ht (41), avy (2), which-key (8), and transient (10). Company had 130 GNU passes and 125 runtime passes before the current source rebuild.
- Fixed five runtime causes: `rename-file` directory targets (two f cases), primitive-function metadata, `#(...)` text properties, headless wrapped `vertical-motion`, and the `time-to-seconds` alias. Its row passes with the current `emacs-time.el` source overlay; Company async tests rose from 117/130 to 125/130 when that module was loaded.
- A fresh no-source suite sweep for Company, Compat, Markdown, and YASnippet had 970 GNU-passing tests and 381 runtime passes. Results are provisional because the rebuilt standalone image rejected the packed dump; Markdown also reports missing `pandoc`. An overlay sweep of the same core packages previously recorded 1,059 GNU / 915 runtime passes across nine added packages.
- Reproduced `eq` identity mismatch for NaN: GNU prints nil for `(eq 0.0e+NaN 0.0e+NaN)`, runtime prints t. Row `par-cxpkg2-float-eq` captures it. The fast native `eq` path currently equates identical float words; fixing it needs a float identity representation decision because equal-valued boxed floats can lose whether they were separately allocated. No package code was changed.
- Callgrind completed GNU/runtime counts for all 24 packages. The largest load-time ratios were Helm 643/118 ms, Markdown 504/107 ms, and YASnippet 592/143 ms. Their hot paths point to runtime reader escape/string handling and evaluator call dispatch. Counts and load timings are in `docs/packages/cxpkg2.md`.
- The clean standard `standalone-reader` rebuild completed and wrote its stamp, but its target still rejects `build/nemacs-runtime.dump` as an incomplete version 6 image. The dump is from a different runtime build. `run-par-dump-rows.py` consequently fails before each row; a post-build package sweep likewise produced zero eligible runtime tests because loads failed with `wrong-type-argument (consp nil)`. Do not count those results.
- Counts at this handoff: 24 package pins compared; baseline 1,059 GNU / 915 runtime cases across nine added suites, plus 207 exact matches across LSP, Helm, f, ht, avy, which-key, and transient; five causes fixed; 589 GNU-passing cases currently fail in the provisional Company/Compat/Markdown/YASnippet sweep (970 GNU / 381 runtime). Remaining test results and causes are open.

## Left / next

1. Identify the exact command to produce `build/nemacs-runtime.dump` for the newly built target; then rerun the row selfgate and package suite. Until that is fixed, no post-build runtime suite results are countable.
2. Fix remaining GNU-passing package failures by cause, starting with float identity, then the Company/Markdown/Compat/YASnippet deltas.
3. Finish Magit-section and Flycheck GNU test setup, then recount all package suites.
4. Run final gates, preflight, and tier-precheck; update the table and handoff totals, then push.

## anvil

- Helped: `nested-defun-read` found the runtime `time-to-seconds` and `hash-table-contains-p` owners and GNU's `arithcompare`; `file-read` inspected exact source; `file-replace-string` edited Lisp; `nested-parens-check` checked structure.
- Failed or misled: `defs-index-rebuild` stayed empty; `nested-defun-read` could not parse GNU C `arithcompare`; an early multiline `file-replace-string` attempt failed without a change. A full-prelude package overlay failed because `nelisp-stdlib-prelude.el` ran before its required `old` variable initialization. The standalone build ended with inputs-changed-during-build, so its image and dump do not match.
- Up to three useful additions/options: a C-function-aware nested reader, package runner setup that mirrors GNU's `-Q` startup, and a build wrapper that rejects source changes before spending time on the standalone build. The existing `file-read-regexp` patch remains useful.
