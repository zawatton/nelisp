# cxkeys1 handoff

Counts: 109 map symbols and 51 mode names attempted. On the current loaded map image, 106/109 map shapes match; the remaining three are the global Tools and two Occur menu entries. The map snapshot row counts are 4,480 GNU / 4,480 runtime. Mode setup is 281/281 rows: 47 completed snapshots, two identical mode errors (`vc-dir-mode`, `occur-edit-mode`), and two unavailable names (`json-mode`, `vc-log-mode`).

Thirteen owner causes are complete across pushed history and this turn. Current focused results: menu keyword parsing 1/1; menu prompt position 1/1; headless GUI events 11/11; calendar scrollbar bindings 4/4; expanded mode setup 281/281. The new `messages-buffer-mode` abbrev table is initialized and registered by name, matching GNU.

Existing map objects in the current dump predate the two easy-menu fixes. Bake a fresh dump after current Lisp changes and rerun the maps; treat the remaining menu rows as provisional until then. The Tools menu remains visible in GNU batch and is retained in the census.

Next: bake the fresh runtime dump, rerun maps/modes, and address any live menu differences. Expand `where-is-internal`, remapping, and setup probes beyond this sample; exhaustive all-major/minor-mode keymaps and all local-variable/syntax/abbrev/font-lock state remain incomplete.

Anvil: `defs-search`, `nested-defun-read`, `file-read`, `file-replace-string`, `file-create`, and `nested-parens-check` helped. Activating every mode misled the census because runtime `map-keymap` included inherited entries; only `lisp-data-mode` activation is retained. No anvil patch was needed.