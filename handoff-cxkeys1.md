# cxkeys1 handoff

Counts: 72 groups compared (41 keymap symbols, 31 major/minor modes); 69 currently equal; 7 fix causes completed; 3 mismatch groups left.
- Expanded map snapshot: 39/41 maps match (2,850/2,844 rows). `button-buffer-map` and `help-mode-map` now match 4/4 and 42/42. Left: compilation menu canonical form and runtime-only `emacs-ielm-mode-map` (6 bindings, no same-named GNU map); the character range keys are normalized numerically.
- Modes: 30/31 match. `help-mode` now has the GNU 36 direct map entries; `shell-mode` indentation sample still reports `(void-function nil)` in runtime.
- Focused rows: expanded maps 2,850/2,844; modes 166/168; buttons 3/3; specialmap 12/12; global-events 15/15; menu 4/4; wheel 1/1; two-column 4/4.
- Fix causes: C-x 6 / <f2> two-column bindings and C-x a n/p; remove GUI-only wheel, tool-bar, extra tab-line, touch, and scrollbar bindings in noninteractive startup while preserving GNU tab-line entries; install the full VC menu map and filter entry; initialize and register the named text-mode abbrev table.

Validation: `emacs-parity-misc-test.el` ERT 7/7 passed. Combined `emacs-parity-shims-test.el` had one failure in pre-existing `make-char-latin-jisx0201-parity`: its source extractor cannot find `make-char-latin-jisx0201` in `emacs-parity-shims.el`. The focused `par-cxkeys1-menu` and all map/wheel/two-column rows pass with changed owner sources loaded. GNU fixtures are deterministic from `/tmp`.

Fixed cause: the parity shim had prebound `text-mode-abbrev-table` to an unnamed table. GNU `define-derived-mode` skips initialization when that variable is already bound, and the runtime table name registry also needed the text-mode entry. The shim now initializes and registers it; the mode comparison passes.

Next: normalize the compilation menu keymap form, decide how to compare the runtime-only emacs-ielm-mode map with GNU IELM, and fix shell-mode indentation. Before the final push run all required repository gates, tier-precheck, and preflight.
