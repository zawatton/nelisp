# cxkeys1 handoff

Counts: 109 map symbols and 31 sampled mode setups compared. On the current loaded image, 106/109 maps are equal; the 3 remaining shapes are global Tools plus the two Occur menu bindings. Map row counts are 4,480 GNU / 4,480 runtime. Mode setup is 31/31 modes, 168/168 rows with current owner sources loaded.

Twelve owner causes are complete across pushed history and this turn. Focused rows pass: menu keyword parsing 1/1; menu prompt position 1/1; headless GUI events 11/11; calendar scrollbar bindings 4/4; mode setup 168/168. GNU fixtures were regenerated from `/tmp` and the menu prompt fixture was checked for byte stability.

The two easy-menu fixes now construct GNU’s menu item and prompt forms. Existing map objects were loaded before those changes, so bake a fresh runtime dump before treating their remaining census differences as current behavior. The Tools menu remains in the census because GNU batch has it too.

Next: bake a fresh dump after current Lisp changes and rerun map/mode rows; fix any remaining menu differences. Expand `where-is-internal`, remapping, and setup probes beyond the current 31 major modes. The exhaustive all-major/minor-mode census and full local-variable/syntax/abbrev/font-lock comparisons are not done.

Anvil: `defs-search`, `nested-defun-read`, `file-read`, `file-replace-string`, `file-create`, and `nested-parens-check` helped. Activating every mode misled the census because runtime `map-keymap` included inherited entries; only the `lisp-data-mode` activation is retained. No anvil patch was needed.