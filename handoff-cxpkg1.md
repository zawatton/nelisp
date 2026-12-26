# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU. Latest compat run with runtime core fixes loaded: 212/222 GNU-passing tests pass. The other nine packages retain 432 passing tests from the prior census, giving 644/1,349 and 705 measured differences. The package suite cannot run on the rebuilt dynamic image because loading GNU `tramp` stops in vendored `xdg.el`.
- Comparison rows: 13 run, 13 equal. Runtime causes fixed with rows: 13 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`, exponent-form `rgbi` parsing, `executable-find`, scratch startup and mode, `major-mode--suspended` permanence, custom completing-read dispatch, and `regexp-opt` charset/grouping).
- The dynamic runtime rebuilt successfully. Direct checks passed for byte8 search, executable lookup, scratch initialization, and major-mode permanence. The repository dump used by par-dump only pairs with `target/nelisp`; all 13 rows pass there.
- Remaining compat differences: color-blend NaN, color parser, executable-find with a mock remote directory, mock remote temp files, minibuffer-history state, glyph compose/decompose, string replace/search, and temporary-file-directory remote behavior. `trusted-content-p` fails under GNU too and is outside the denominator.
- Next: isolate `minibuffer-history-value` and glyph normalization. Reassess mock remote behaviors and float NaN identity as design boundaries. Loading the full startup prelude in the package checker was tried once and broke compat tests with a frame-state error; that load was removed.

## Environment

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked.
- Dynamic compat was retried twice and stops on `(stringp nil)` while loading vendored `xdg.el` as part of GNU `tramp`; no vendor edits are allowed.

## anvil

- Used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `nested-parens-check`, `file-create`, `file-replace-string`, `file-append`, `anvil-affected`, `anvil-golden`, and `anvil-log`.
- `anvil-affected` needs the fetched `origin/lane/cloud-base-r188d` ref. `anvil-golden` needs absolute command paths because it runs from an unrelated directory. No anvil patch is written.
