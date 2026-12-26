# cxkeys1 handoff

# cxkeys1 handoff

Counts: 109 map symbols and 51 mode names attempted. The latest all-map run has 4,588 GNU/runtime rows and passes when `emacs-parity-shims.el` is loaded; the bare dump is 4,588 rows with six row mismatches, all in the global Tools menu's VC entry. Mode setup passes 281/281 rows with the five source owners loaded: 47 complete snapshots, two identical mode errors (`vc-dir-mode`, `occur-edit-mode`), and two unavailable names (`json-mode`, `vc-log-mode`). The all-map query loop now emits `where-is-internal`, remapping lookup, and active TAB binding for 109 maps.

Sixteen owner causes are complete across pushed history and this turn. Focused rows pass: menu keywords 1/1; menu prompt/separator 1/1; headless GUI events 11/11; calendar scrollbar bindings 4/4; maps 4,588/4,588 with the shim; mode setup 281/281 with source owners. The messages mode abbrev table matches GNU by name. Unique separator key symbols preserve repeated separators.

Next: extend the major/minor mode census beyond 51 names, starting from batch-loaded mode map definitions under `lisp/` and `packages/`; add local-state, syntax, abbrev, font-lock, indentation, and hook probes for each new mode. Then fix source/runtime differences at the owning definitions and run the standard final gates before the final push.

Anvil: `defs-search`, `nested-defun-read`, `file-read`, `file-replace-string`, `file-create`, and `nested-parens-check` helped. Activating all modes misled the census because `map-keymap` included inherited entries; only `lisp-data-mode` activation is retained. The bare dump omitted the loaded VC menu shim, so a source-loaded comparison is necessary for that row. Exhaustive mode coverage and final gates are not done.
