# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU. Fresh compat-only run: 206/222 GNU-passing tests also pass in the prebuilt runtime; adding the prior results for the other nine packages gives 638/1,349 and 711 differences. The package suite cannot yet run on the rebuilt dynamic image because it stops in vendored `xdg.el` while loading GNU `tramp`.
- Comparison rows: 10 run, 10 equal. Runtime causes fixed with rows: 10 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`, exponent-form `rgbi` parsing, `executable-find`, scratch initialization, and `major-mode--suspended` permanence).
- The dynamic runtime was rebuilt successfully. Its direct row smoke checks passed for byte8 search, executable lookup, scratch initialization, and major-mode permanence. The comparison runner uses the older repository dump, so its par-dump checks use `target/nelisp`; all 10 current rows pass there as well.
- Compat failures still present in the prebuilt census include color-blend NaN, color parser, executable-find, scratch initialization, major-mode suspension, mock remote temp paths, minibuffer history, primitive predicates, read-multiple-choice, glyph compose/decompose, and string search. Several of these are fixed in the source and pass rows but are not reflected in the prebuilt package count. `trusted-content-p` fails under GNU too and is excluded from differences.
- Next: take `read-multiple-choice` and glyph normalization; then reassess mock remote temp-file behavior and float NaN identity as design boundaries. Update the package table after a suite run that can load the rebuilt runtime.

## Environment

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked.
- Dynamic compat was retried twice and stops on `(stringp nil)` while loading vendored `xdg.el` as part of GNU `tramp`; no vendor edits are allowed.

## anvil

- Used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `nested-parens-check`, `file-create`, `file-replace-string`, `file-append`, `anvil-affected`, `anvil-golden`, and `anvil-log`.
- `anvil-affected` needs the fetched `origin/lane/cloud-base-r188d` ref. `anvil-golden` needs absolute command paths because it runs from an unrelated directory. No anvil patch is written.
