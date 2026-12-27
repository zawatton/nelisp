## Progress

- Branch: `cloud/cxman4`; pushed fix commit `d45cabe7c` (`Match lookup-key nil map behavior`). The working tree only has setup-created untracked `.emacs.d/` and `.nelisp-cloud/` directories.
- Manual census: 97 marked example blocks, 222 result/error/print marks and 222 extracted forms. 968 definition directives contain 615 unique callable names; 506 names are mentioned in test sources and 109 remain unmentioned.
- Current comparison inventory: 284 `par-cxman4` row files, 283 have GNU fixtures and are eligible. Prior full sweep covered 282 rows: 233 equal, 49 different. The new `lookup-key-nil` row was compared separately and differs on wrong-arity object data, so current known totals are 283 compared, 233 equal, 50 different. One runtime behavior was fixed: `lookup-key` now returns nil for a nil keymap, as GNU does.
- The updated dynamic runtime built successfully. A direct GNU/runtime check of the new row confirms the nil-map, bound key, empty-key and unbound-key results match. Wrong-arity data still differs because GNU prints a subr object while NeLisp prints the function symbol. `run-par-dump-rows.py` cannot use the dynamic binary because it requires a packed version-6 dump with `nemacs-runtime-dump-reinit`; the older packaged binary still has the old keymap owner. The complete keymaps row also reaches an unavailable `command-remapping` in the dynamic binary.
- Open design decision: represent native subr and compiled-function identity in `wrong-number-of-arguments` data exactly as GNU does, or explicitly accept those row differences. The remaining 109 callable names also need classification and safe coverage; many are minibuffer input, display/window, OS/host, or process operations and are not yet individually resolved.
- GNU batch `yes-or-no-p` could not be made deterministic: direct input reached EOF, and stubbing `read-string` still reached EOF. I removed that incomplete fixture; treat it as input-dependent and revisit only with a bounded minibuffer input mechanism.
- Next: implement a comparison path for the rebuilt runtime, then continue safe callable coverage and repair the highest-frequency remaining behavior before deciding the error-object representation.

## anvil

- Used `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-parens-check`, `file-create`, `file-replace-string`, `anvil-golden`, and `anvil-rowdiff` during this work. `nested-defun-replace` and paren check succeeded for `lookup-key`.
- `defs-index-rebuild` initially got a JSON array where its schema wanted a comma-separated string; corrected invocation worked. `nested-defun-replace` requires `new_form`, not `definition`. `anvil-golden` needs absolute load paths when it runs in its isolated working directory.
- A full runtime build succeeded. `valgrind` setup reported missing `memcheck` for `amd64-linux`; callgrind was not verified. No Anvil patch was warranted.
