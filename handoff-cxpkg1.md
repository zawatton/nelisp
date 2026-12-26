# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU, 608 passed by the last full prebuilt-runtime run; 741 GNU-passing tests still differed there. The fresh build contains the byte8 string-search fix, but a fresh full census has not completed.
- Comparison rows: 5 run, 5 equal. Runtime causes fixed with rows: 5 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`). The rebuilt runtime directly returns `(1 1 1)` for the new mixed-byte row.
- The targeted compat package suite could not complete on the rebuilt dynamic runtime in two launch configurations: without GNU `lisp/net`, it stops at missing `tramp`; with that path and `emacs-version` initialized, it stops during load with `(stringp nil)`. This remains an environment/runtime-load-path blocker, so string-search and string-replace package-suite deltas are not counted yet.
- Next difference group: inspect `compat-closurep` and `compat-primitive-function-p`, where GNU treats `identity` as a primitive and the runtime exposes a byte-code function; then resume the compat failures and other packages.

## Environment and tool notes

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` both report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked yet.
- `anvil-affected` works after fetching the base into `refs/remotes/origin/lane/cloud-base-r188d`; before that it reports a git command failure.
- `anvil-golden` works when the command uses absolute paths because it runs from an unrelated directory. Relative `-l test/...` failed with exit 255.
- Anvil tools used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `file-create`, `file-replace-string`, `file-insert-at-line`, `anvil-affected`, `anvil-golden`, and `anvil-log`. No anvil patch is needed so far.
