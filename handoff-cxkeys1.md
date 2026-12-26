# cxkeys1 handoff

Counts: 109 map symbols and 31 sampled mode setups compared. 106 map symbols currently match the loaded census image; the remaining 3 map shapes are global Tools and the two Occur menu bindings. Map snapshot row counts are 4,480 GNU / 4,480 runtime. Mode setup is 31/31 modes and 168/168 rows with current owner sources loaded.

Twelve owner causes are complete across pushed history and this turn. Focused rows: menu keyword parsing 1/1; menu prompt position 1/1; headless GUI bindings 11/11; calendar scrollbar bindings 4/4; mode setup 168/168. The headless cleanup removes GUI wheel and chrome events while retaining GNU batch toolbar and tab-line bindings.

Stale-image detail: new `easy-menu-convert-item` and `easy-menu-create-menu` fixes pass focused GNU rows, but the current dump still contains `occur-mode-map` objects created before those changes. The map census still shows the previous prompt layout until a fresh image is baked. The Tools menu also differs in the current loaded image; it remains visible in the census.

Next: bake a fresh dump after current Lisp changes and rerun the map/mode rows. Then fix any remaining Tools/Occur menu differences. Expand `where-is-internal`, remapping, and setup probes beyond the current 31 major modes. The exhaustive all-major/minor-mode census and full local-variable/syntax/abbrev/font-lock comparisons are not done.

Anvil: `defs-search`, `nested-defun-read`, `file-read`, `file-replace-string`, `file-create`, and `nested-parens-check` helped. Activating every mode was misleading because runtime `map-keymap` exposed inherited bindings; only `lisp-data-mode` activation is retained. No anvil patch was needed.