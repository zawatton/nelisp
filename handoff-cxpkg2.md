# cloud/cxpkg2 handoff

## Status

- Compared 24 pinned packages: the original 14 plus 10 added suites. No third-party source is checked into this repository. All 24 production sets byte-compile without GNU/runtime errors. `magit-section` is the one load/test setup failure; its GNU runner errors on `magit-auto-revert-mode`, so it contributes zero GNU-passing test cases.
- Current completed added-suite counts: compat 222/204, markdown-mode 536/466, yasnippet 82/36, ht 41/41, avy 2/2, rainbow-delimiters 24/14, which-key 8/8, transient 10/10, and f 134/134 after its fix. These nine have 1,059 GNU passes; 915 runtime passes in the completed baseline sweep.
- 207 cases matched in the completed baseline rows for lsp-mode (9), helm (3), f (134), ht (41), avy (2), which-key (8), and transient (10). Company had 130 GNU passes and 125 runtime passes before the current source rebuild.
- Fixed five runtime causes: `rename-file` directory targets (two f cases), primitive-function metadata (comparison row passes), `#(...)` text properties (comparison row passes), headless wrapped `vertical-motion` (comparison row passes), and the `time-to-seconds` alias (Company async suite 117/130 to 125/130 when current `emacs-time.el` is loaded). The time alias comparison row passes with the source overlay; the standalone image still needs a clean rebuild to include it.
- A fresh default-image sweep returned Company 117/130, Compat 168/222, Markdown 78/536, YASnippet 18/82; this image rejected the packed dump and Markdown’s runtime failures include missing `pandoc`. These are provisional and are not replacing prior baseline counts.
- Callgrind completed GNU/runtime counts for all 24 packages. The largest load-time ratios were Helm 643/118 ms, Markdown 504/107 ms, and YASnippet 592/143 ms. Their hot paths point to runtime reader escape/string handling and evaluator call dispatch. Counts and load timings are in `docs/packages/cxpkg2.md`.
- A standard `standalone-reader` rebuild is running with current source changes. The earlier dynamic binary rejected the available packed image and was excluded from package counts.

## Left / next

1. Finish the standard runtime build and verify the default binary includes the reader and vertical-motion fixes.
2. Rerun package ERT/buttercup suites against that binary, prioritizing Company, Markdown, Compat, and YASnippet; replace pending before/after table counts. The custom source-loader overlay runs for Company/Markdown did not finish cleanly and are not counted.
3. Run the requested final gates and `tier-precheck`, update this handoff with final compared/equal/fixed/left totals, then push.

## anvil

- Helped: `nested-defun-read` located runtime owners and GNU source, `file-read` inspected exact source sections, `file-replace-string` made small Lisp edits, and `nested-parens-check` checked structure.
- Failed or misled: `defs-index-rebuild` returned `starting` but the index remained empty, so direct nested reads were more useful. A dynamic-binary Callgrind sweep was invalid because that binary rejected the available image; the completed counts use the standard prebuilt runtime.
- Up to three useful additions/options: a working `file-read-regexp` (the patch is already in `anvil-patch/`), a package runner test-setup initializer shared by GNU/runtime, and a job-aware index status tool.
