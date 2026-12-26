# cxkeys1 handoff

Counts: 20 core groups compared (11 keymaps, 9 modes); 19 currently equal; 3 fix causes completed; 1 core group still different.
- Map snapshot: 11/11 equal, 1,796/1,796 output rows with changed owner sources loaded.
- Modes: 8/9 equal. `text-mode` local abbrev table remains nil instead of `text-mode-abbrev-table`.
- Focused rows: map 1796/1796 match; menu 4/4 match; wheel 1/1 match; two-column 4/4 match; modes 48/48 rows with the text-mode abbrev mismatch.
- Fix causes: C-x 6 / <f2> two-column bindings and C-x a n/p; remove GUI-only wheel, tool-bar, extra tab-line, touch, and scrollbar bindings in noninteractive startup while preserving GNU tab-line entries; install the full VC menu map and filter entry.

Validation: `emacs-parity-misc-test.el` ERT 7/7 passed. Combined `emacs-parity-shims-test.el` had one failure in pre-existing `make-char-latin-jisx0201-parity`: its source extractor cannot find `make-char-latin-jisx0201` in `emacs-parity-shims.el`. The focused `par-cxkeys1-menu` and all map/wheel/two-column rows pass with changed owner sources loaded. GNU fixtures are deterministic from `/tmp`.

Deferred cause (failed twice): minimal repro is `(with-temp-buffer (text-mode) (abbrev-table-name local-abbrev-table))`; GNU returns `text-mode-abbrev-table`, runtime nil. GNU source is `$GNU_SRC/lisp/textmodes/text-mode.el` (`define-derived-mode text-mode nil ...`). Loading that source alone or trying an `emacs-mode` hook fixup did not change the runtime result; the hook experiment was reverted. Revisit text-mode abbrev-table initialization.

Next: fix the remaining text-mode difference, then broaden major/minor mode inventory beyond the current 9 modes and 11 base maps. Before the final push run all required repository gates, tier-precheck, and preflight.
