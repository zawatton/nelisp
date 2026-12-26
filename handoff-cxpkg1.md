# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU. Fresh compat-only run: 206/222 GNU-passing tests also pass in the prebuilt runtime; adding the prior results for the other nine packages gives 638/1,349 and 711 differences. Recent source fixes are not yet reflected in that prebuilt image.
- Comparison rows: 10 run, 10 equal. Runtime causes fixed with rows: 10 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`, exponent-form `rgbi` parsing, `executable-find`, scratch-mode initialization, and `major-mode--suspended` permanence).
- Dynamic compat suite still stops while loading GNU's `tramp` dependency from vendored `xdg.el` with `(stringp nil)`; no dynamic package-suite delta is counted. Compat failures still present in the prebuilt run include color blend NaN, color parser, executable-find, scratch initialization, major-mode suspension, mock remote temp paths, minibuffer history, primitive predicates, read-multiple-choice, glyph compose/decompose, and string search. `trusted-content-p` fails under GNU too and is excluded from differences.
- Next step: finish the dynamic rebuild and rerun compat; then take the next package failure. Investigate mock remote temp-directory behavior and float NaN identity as possible design boundaries.

## Environment and tool notes

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` both report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked yet.
- `anvil-affected` works after fetching the base into `refs/remotes/origin/lane/cloud-base-r188d`; before that it reports a git command failure.
- `anvil-golden` works when the command uses absolute paths because it runs from an unrelated directory. Relative `-l test/...` failed with exit 255.
- Anvil tools used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `nested-parens-check`, `file-create`, `file-replace-string`, `file-append`, `anvil-affected`, `anvil-golden`, and `anvil-log`. No anvil patch is needed so far.
