# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU. Compat run with current runtime Lisp loaded: 210/222 GNU-passing tests pass. Combining the prior results for the other nine packages gives 642/1,349 and 707 measured differences. The dynamic suite stops in vendored `xdg.el` while loading GNU `tramp`.
- Comparison rows: 12 run, 12 equal. Runtime causes fixed with rows: 12 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`, exponent-form `rgbi` parsing, `executable-find`, scratch initialization and variables, `major-mode--suspended` permanence, and custom completing-read dispatch).
- Dynamic runtime rebuilt successfully. Direct smoke checks passed for byte8 search, executable lookup, scratch initialization, and major-mode permanence. The par-dump runner uses `target/nelisp` with its repository dump; all 12 rows pass there.
- Remaining compat differences in the latest run: color-blend NaN, color parser, executable-find remote mock, scratch initialization, mock remote temp files, minibuffer history state, regexp-opt, glyph compose/decompose, string replace/search, and temporary-file-directory remote behavior. `trusted-content-p` fails under GNU too, so it is outside the GNU-passing denominator. Source fixes already covered by rows may remain in the prebuilt count if the package setup reaches a separate remote-only path.
- Next: inspect why current setup still leaves the executable-find remote mock red; then isolate `minibuffer-history-value` and glyph normalization. Remote temp-file behavior and float NaN identity need a design decision if they require adding remote filesystem support or changing float representation.

## Environment

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked.
- Dynamic compat was retried twice and stops on `(stringp nil)` while loading vendored `xdg.el` as part of GNU `tramp`; no vendor edits are allowed.

## anvil

- Used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `nested-parens-check`, `file-create`, `file-replace-string`, `file-append`, `anvil-affected`, `anvil-golden`, and `anvil-log`.
- `anvil-affected` needs the fetched `origin/lane/cloud-base-r188d` ref. `anvil-golden` needs absolute command paths because it runs from an unrelated directory. No anvil patch is written.
