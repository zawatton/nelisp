# cxpkg1 handoff

## Progress

- Package census: 10 pinned packages, 1,349 upstream tests passed by GNU. Latest focused compat run with the byte8 runtime definition loaded: 218/222 GNU-passing tests pass. The other nine packages retain 432 passing tests from the all-package census, giving 650/1,349 and 699 measured differences. The focused run took 473 ms to load the runtime versus 60 ms for GNU. The package suite cannot run on the rebuilt dynamic image because loading GNU `tramp` stops in vendored `xdg.el`.
- Comparison rows: 15 run, 15 equal. Runtime causes fixed with rows: 15 (`hash-table-contains-p`, `loop` alias, bootstrap `fill-region`, regexp `$` context, byte8 `string-search`, primitive tagging for `identity`, exponent-form `rgbi` parsing, `executable-find`, scratch startup and mode, `major-mode--suspended` permanence, custom completing-read dispatch, `regexp-opt` charset/grouping, minibuffer history binding, and byte8/multibyte `string-search` used by `string-replace`).
- The dynamic runtime rebuilt successfully. Direct checks passed for byte8 search, executable lookup, scratch initialization, and major-mode permanence. The repository dump used by par-dump only pairs with `target/nelisp`; all 15 rows pass there.
- Remaining compat differences: `color-blend` NaN, `executable-find` with a mock remote directory, mock remote temp files, and temporary-file-directory remote behavior. `trusted-content-p` fails under GNU too and is outside the denominator. Glyph compose/decompose and byte8 string replace/search now pass.
- Next: continue the largest remaining GNU-passing package group, starting with Evil’s `evil-mode-buffers` runtime failure. The 4 remaining compat differences are documented below as runtime design decisions (NaN identity and remote handler support). The latest runtime byte8 guard now bypasses native search for any unibyte needle containing a high byte, and handles both unibyte and multibyte haystacks; the focused replacement row passes both forms. Compat fallback implementations still use regexp matching and may retain separate differences. Some individual package test processes hit the 120-second limit; the full census completed and its verdict is in `/tmp/cxpkg1-compat-byte8.log`. Reassess mock remote behaviors and float NaN identity as design boundaries. Loading the full startup prelude in the package checker was tried once and broke compat tests with a frame-state error; that load was removed.

## Environment

- Refreshed setup was run from `origin/lane/cloud-base-r188d`; `. /tmp/nelisp-cloud/env` is required in every shell.
- Valgrind is unavailable in this image: setup and `valgrind --version` report missing `memcheck` for `amd64-linux`. Instruction-count profiling is not checked.
- Dynamic compat was retried twice and stops on `(stringp nil)` while loading vendored `xdg.el` as part of GNU `tramp`; no vendor edits are allowed.

## anvil

- Used: `defs-index-rebuild`, `defs-search`, `nested-defun-read`, `nested-defun-replace`, `nested-defun-list`, `nested-parens-check`, `file-create`, `file-replace-string`, `file-append`, `anvil-affected`, `anvil-golden`, and `anvil-log`.
- `anvil-affected` needs the fetched `origin/lane/cloud-base-r188d` ref. `anvil-golden` needs absolute command paths because it runs from an unrelated directory. `file-replace-string` requires `old-string` and `new-string`; my first attempts used the wrong parameter names. `nested-defun-read` only finds ordinary `defun`, so it did not read Compat’s `compat-defun`. The full `file-read` output was too large to inspect efficiently. Highest-value additions: nested read support for `compat-defun`; package-check now accepts `PKG_CHECK_TEST` for one named ERT test; concise failure summaries with test assertion and actual/expected values. No anvil patch is written.

## Open design notes

- `compat-color-blend`: two independently computed colors contain NaN components. GNU `cl-equalp` says the vectors are unequal; the runtime says equal because `eq` collapses separately computed NaNs. Fixing this likely changes float identity/object allocation behavior in the runtime core. GNU source: `cl-extra.el` `cl-equalp` first checks `eq`, then numeric `=`.
- Remote compat tests use `default-directory` `/mock::/`. GNU Tramp supplies the handler behavior; the standalone runtime has no equivalent handler. Two package runs show `executable-find "sh" t` returning nil (GNU expects `/usr/bin/sh` or `/bin/sh`), `make-nearby-temp-file` returning `/mock:debian:/compat-tests...` instead of a path under `/tmp`, and `temporary-file-directory` signaling `wrong-type-argument stringp nil`. A fix requires a runtime decision about remote handler support / Tramp integration; no package edits were made.
- A separate all-package census still has unresolved differences outside compat. For example, the pinned Evil suite has many GNU-passing tests that fail in the runtime with `void-variable evil-mode-buffers`; the first ERT test passes in GNU and fails in the runtime. Continue with that group after the compat design choices.

- Namespace gate: `ns-gate` and `ns-inventory` pass after syncing bootstrap/runtime definitions for `string-search`, `regexp-opt`, and `executable-find`, removing the divergent scratch-buffer stub, and adding reasoned collision pins. The inventory reports 7 stale pins that can be removed; no threshold was raised. `lisp-byte-compile`, `ns-gate`, and `ns-inventory` passed after the latest sync. Run the remaining full gate suite again before the last push.
