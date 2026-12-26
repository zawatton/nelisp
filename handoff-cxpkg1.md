# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU, 611 passed by the latest prebuilt-runtime compat run plus unchanged results for the other nine packages; 738 GNU-passing tests still differed there. The string-search, identity, and new rgbi fixes have not yet been counted in a fresh full package matrix.
- Comparison rows: 7 run, 7 equal. Runtime causes fixed with rows: 7 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`, exponent-form `rgbi` parsing).
- Dynamic compat suite still stops while loading GNU's `tramp` dependency from vendored `xdg.el` with `(stringp nil)`; no package-suite delta is counted for the latest fixes. The prebuilt compat run completes with 179 GNU-passing cases also passing in Nelisp.
- Next difference group: `compat-color-blend` gets `NaN` for zero-alpha inputs, followed by `compat-string-glyph-compose`/`decompose` passing `[97 768]` to a numeric-or-marker API. Read their GNU owners and fix one cause at a time.

## Environment and tool notes

- Package checker now sets runtime `emacs-version` to 31.1 and includes GNU `lisp/net`; prebuilt compat tests complete, while the dynamic image still fails in `xdg.el`.
- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` both report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked yet.
- `anvil-affected` works after fetching the base into `refs/remotes/origin/lane/cloud-base-r188d`; before that it reports a git command failure.
- `anvil-golden` works when the command uses absolute paths because it runs from an unrelated directory. Relative `-l test/...` failed with exit 255.
- Anvil tools used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `file-create`, `file-replace-string`, `file-insert-at-line`, `anvil-affected`, `anvil-golden`, and `anvil-log`. No anvil patch is needed so far.
