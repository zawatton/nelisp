# cxkeys1 handoff

Counts: 27 core groups compared (18 keymaps, 9 modes); 27 currently equal; 4 fix causes completed; 0 differences in the current census.
- Map snapshot: 18/18 equal, 2,174 recursive binding entries plus 33 map/query headers and results (2,207 output rows) with changed owner sources loaded.
- Modes: 9/9 equal. The text-mode abbrev table is now registered by name and assigned in fresh buffers.
- Focused rows: map 2207/2207; menu 4/4; wheel 1/1; two-column 4/4; modes 48/48 all match.
- Fix causes: C-x 6 / <f2> two-column bindings and C-x a n/p; remove GUI-only wheel, tool-bar, extra tab-line, touch, and scrollbar bindings in noninteractive startup while preserving GNU tab-line entries; install the full VC menu map and filter entry; initialize and register the named text-mode abbrev table.

Validation: `emacs-parity-misc-test.el` ERT 7/7 passed. Combined `emacs-parity-shims-test.el` had one failure in pre-existing `make-char-latin-jisx0201-parity`: its source extractor cannot find `make-char-latin-jisx0201` in `emacs-parity-shims.el`. The focused `par-cxkeys1-menu` and all map/wheel/two-column rows pass with changed owner sources loaded. GNU fixtures are deterministic from `/tmp`.

Fixed cause: the parity shim had prebound `text-mode-abbrev-table` to an unnamed table. GNU `define-derived-mode` skips initialization when that variable is already bound, and the runtime table name registry also needed the text-mode entry. The shim now initializes and registers it; the mode comparison passes.

Next: add the next batch of batch-loadable major/minor modes and their local keymaps, then fix any concrete mismatches. Before the final push run all required repository gates, tier-precheck, and preflight.
