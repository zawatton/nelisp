# cxkeys1 handoff

Counts: 109 map symbols and 51 mode names attempted. On the current loaded map image, 106/109 map shapes match; three map rows remain (Tools and two Occur menu representations). The map snapshot has 4,480 GNU and 4,480 runtime rows. Mode setup has 281/281 rows: 47 completed snapshots, two identical mode errors (`vc-dir-mode`, `occur-edit-mode`), and two unavailable names (`json-mode`, `vc-log-mode`).

Fourteen owner causes are complete across pushed history and this turn. Focused rows pass: menu keywords 1/1; menu prompt plus separator and toggle properties 1/1; headless GUI events 11/11; calendar scrollbar bindings 4/4; mode setup 281/281. The messages mode table now matches GNU by name.

The menu prompt/separator fixes pass with the conversion cache cleared. Existing map snapshots may retain cached menu objects, so bake a fresh image after these changes and rerun maps before choosing the next menu fix. Tools and Occur remain visible in the census.

Next: bake a fresh runtime dump, rerun map/mode rows, and fix live menu differences. Expand `where-is-internal`, remapping, and setup probes beyond the current 51 names. Exhaustive all-major/minor-mode keymaps and full local-variable/syntax/abbrev/font-lock comparisons remain incomplete.

Anvil: `defs-search`, `nested-defun-read`, `file-read`, `file-replace-string`, `file-create`, and `nested-parens-check` helped. Activating all modes misled the census because runtime `map-keymap` included inherited entries; only `lisp-data-mode` activation remains. No anvil patch was needed.