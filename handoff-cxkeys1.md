# cxkeys1 handoff

Counts: 72 groups compared (41 keymap symbols, 31 major/minor modes); 71 currently equal; 8 fix causes completed; 1 unresolved map group.
- Expanded map snapshot: 40/41 maps match (2,850/2,844 rows). `button-buffer-map` and `help-mode-map` match 4/4 and 42/42; compilation menu keymap parents normalize to the same GNU form. One runtime-only `emacs-ielm-mode-map` has six bindings and no same-named GNU map.
- Modes: 31/31 match, 168/168 rows. `shell-mode` now indents the same sample after restoring GNU’s `indent-region-function` default.
- Focused rows: expanded maps 2,850/2,844; modes 168/168; shell-indent 4/4; buttons 3/3; specialmap 12/12; global-events 15/15; menu 4/4; wheel 1/1; two-column 4/4.
- Fix causes: C-x 6 / <f2> two-column bindings and C-x a n/p; remove GUI-only wheel, tool-bar, extra tab-line, touch, and scrollbar bindings in noninteractive startup while preserving GNU tab-line entries; install the full VC menu map and filter entry; initialize and register the named text-mode abbrev table.

Validation: `emacs-parity-misc-test.el` ERT 7/7 passed. Combined `emacs-parity-shims-test.el` had one failure in pre-existing `make-char-latin-jisx0201-parity`: its source extractor cannot find `make-char-latin-jisx0201` in `emacs-parity-shims.el`. The focused `par-cxkeys1-menu` and all map/wheel/two-column rows pass with changed owner sources loaded. GNU fixtures are deterministic from `/tmp`.

Fixed cause: the parity shim had prebound `text-mode-abbrev-table` to an unnamed table. GNU `define-derived-mode` skips initialization when that variable is already bound, and the runtime table name registry also needed the text-mode entry. The shim now initializes and registers it; the mode comparison passes.

Next: compare the runtime-only in-process IELM map against GNU inferior-emacs-lisp-mode, then inventory further batch-loaded major/minor maps beyond this 31-mode set. Before the final push run all required repository gates, tier-precheck, and preflight.
