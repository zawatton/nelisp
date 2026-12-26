# cxkeys1 handoff

Counts: 71 groups compared (40 keymaps, 31 major/minor modes); 68 currently equal; 6 fix causes completed; 3 mismatch groups left.
- Expanded map snapshot: 38/40 maps match (2,841/2,839 rows). `special-mode-map` and compilation/dired descendants now match at 22, 42, 40, and 164 bindings; batch global events now match 15/15. Left: `help-mode-map` 38/42 and `emacs-ielm-mode-map` 6/0.
- Modes: 30/31 match. One help local-map count differs (33/36); shell-mode indentation sample has `(void-function nil)` runtime.
- Focused rows: expanded maps 2,841/2,839; modes 166/168; specialmap 12/12; global-events 15/15; menu 4/4; wheel 1/1; two-column 4/4.
- Fix causes: C-x 6 / <f2> two-column bindings and C-x a n/p; remove GUI-only wheel, tool-bar, extra tab-line, touch, and scrollbar bindings in noninteractive startup while preserving GNU tab-line entries; install the full VC menu map and filter entry; initialize and register the named text-mode abbrev table.

Validation: `emacs-parity-misc-test.el` ERT 7/7 passed. Combined `emacs-parity-shims-test.el` had one failure in pre-existing `make-char-latin-jisx0201-parity`: its source extractor cannot find `make-char-latin-jisx0201` in `emacs-parity-shims.el`. The focused `par-cxkeys1-menu` and all map/wheel/two-column rows pass with changed owner sources loaded. GNU fixtures are deterministic from `/tmp`.

Fixed cause: the parity shim had prebound `text-mode-abbrev-table` to an unnamed table. GNU `define-derived-mode` skips initialization when that variable is already bound, and the runtime table name registry also needed the text-mode entry. The shim now initializes and registers it; the mode comparison passes.

Next: resolve help-mode button bindings and the ielm map name, then address shell-mode indentation. Before the final push run all required repository gates, tier-precheck, and preflight.
