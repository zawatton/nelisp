# cxkeys1 handoff

Counts at this checkpoint: 127 groups compared (109 map symbols and 18 additional map/mode query groups, plus 31 mode setup groups counted below); 125 map groups equal, 2 Occur map groups retain one menu representation cause; all 31/31 sampled major modes match 168/168 rows when changed owner sources are loaded. Ten owner fixes are complete, including this turn’s easy-menu keyword-active fix and calendar scrollbar alignment.

Map census: 109 map symbols, 4,480 GNU rows. The expanded comparison has only the two `occur-mode-map` / `occur-edit-mode-map` menu rows left; source-level minimal menu keyword row passes 1/1. The `lisp-data-mode-map` probe now activates `lisp-data-mode` so its inherited parent bindings are included.

Mode census: 31/31 modes, 168/168 with owner sources loaded (`emacs-parity-shims`, `emacs-parity-misc`, `emacs-mode-builtins`, `emacs-button-builtins`, `emacs-textmodes-stub`). The shell indentation sample remains 4/4. The runtime-only IELM map and per-map `where-is-internal` / remapping coverage are still not complete.

Next: rebuild the dynamic runtime so the new easy-menu owner is in the batch image, rerun the expanded map row, then fix any remaining Occur prompt/entry shape difference. After that expand the per-map queries and local-variable/syntax/abbrev/font-lock census. Run the required final gates and tier-precheck before the last push.

Anvil: `defs-search`, `nested-defun-read`, `file-read`, `file-replace-string`, `file-create`, and `nested-parens-check` helped. Initial broad dynamic activation misled the map census because runtime `map-keymap` included inherited entries from activated modes; it was removed and the single `lisp-data-mode` activation retained. No anvil addition was needed.