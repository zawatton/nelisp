# cxkeys1 handoff

Counts: 20 groups compared (11 maps, 9 modes); 18 currently equal; 1 cause fixed; 2 groups still different.
- Maps: 11 compared; 10 equal, 1 different (`global-map`). The map row uses canonical values for function objects and buffers; current GNU/runtime row totals are 1,796 / 1,913 with the runtime source loaded.
- Modes: 9 compared; 8 equal, 1 different (`text-mode` local abbrev table).
- Fixed cause: seeded GNU's `C-x 6` and `<f2>` two-column prefix, plus the `C-x a n/p` abbrev jump keys. `test/par-cxkeys1-two-column` passes against GNU when loading the changed owner source.
- Still different: runtime has 124 extra global mouse-wheel/scroll-bar entries, and global menu entries differ; text-mode local abbrev table is nil instead of `text-mode-abbrev-table`. No owner fix for these yet.

Deferred cause (failed twice): minimal repro is `(with-temp-buffer (text-mode) (abbrev-table-name local-abbrev-table))`; GNU returns `text-mode-abbrev-table`, runtime nil. GNU owner source is `$GNU_SRC/lisp/textmodes/text-mode.el` (`define-derived-mode text-mode nil ...`). Loading that source alone or trying an `emacs-mode` hook fixup did not change the runtime result; the hook experiment was reverted. Revisit actual early mode preload/abbrev-table initialization.

Next: trace who installs the runtime wheel events and menu keymaps, then fix the largest remaining `global-map` delta at its owner. After that return to text-mode abbrev setup and expand mode/map coverage beyond the current 11 maps and 9 modes.
