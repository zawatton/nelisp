# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU, 611 passed by the latest prebuilt-runtime compat run plus unchanged results for the other nine packages; 738 GNU-passing tests still differ. The fresh runtime has the byte8 string-search fix; the new identity primitive fix is in source but not yet in a rebuilt image.
- Comparison rows: 6 run, 6 equal. Runtime causes fixed with rows: 6 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`). The primitive row directly returns GNU's `(nil t t)` after loading the updated marker.
- Dynamic compat suite still stops while loading GNU's `tramp` dependency from vendored `xdg.el` with `(stringp nil)`; no package-suite delta is counted for the new string-search or identity fixes yet. The prebuilt compat run completes with 179 GNU-passing cases also passing in Nelisp.
- Next difference: `compat-color-values-from-color-spec` rejects exponent-form `rgbi` components (`1e-3`, `1.0e-2`, `1e0`) because the runtime regexp only allows digits and dots. Read GNU `src/xfaces.c` and fix this runtime parser; then continue with color blending and other compat failures.

## Environment and tool notes

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` both report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked yet.
- `anvil-affected` works after fetching the base into `refs/remotes/origin/lane/cloud-base-r188d`; before that it reports a git command failure.
- `anvil-golden` works when the command uses absolute paths because it runs from an unrelated directory. Relative `-l test/...` failed with exit 255.
- Anvil tools used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `file-create`, `file-replace-string`, `file-insert-at-line`, `anvil-affected`, `anvil-golden`, and `anvil-log`. No anvil patch is needed so far.
