# Handoff: gnutest1 (GNU test/src on the runtime), branch cloud/gnutest1

"Before" (merge of lane/cloud-base-r188c, 077840127): 1272 tests pass on GNU here, 941 of these pass on the runtime.
Table: docs/gnu-tests/gnutest1.md. Raw run: handoff-gnutest1/before-run.txt. There is no "after" run yet.

## Done, pushed; each compared with GNU by its par row
- tools/ai/gnu-test-run.py (runner); merge of r188c, built and baked.
- keymap lookups; set-buffer-multibyte; buffer-swap-text; buffer-modified-p `autosaved`; indirect buffers; read-key-sequence.
- Batch minibuffer reads stdin (par-batch-minibuffer); call-interactively as callint.c (par-interactive-codes).
  Both compared only by loading the changed sources over the base build, not on a build that contains them.
  Host ERT of command-loop and minibuffer files: same failures as the unchanged base (2 + 1 + 2).

## In the last commit (WIP): NO native build contains it; the second build was stopped before it finished
- Circular walks: scripts/nelisp-standalone-build.el, lisp/nelisp-cc-sf-let-star.el, prelude; test/par-circular-walks.
- Syntax escapes: lisp/nelisp-cc-fx-call-primitives.el, prelude, emacs-syntax-table.el; test/par-syntax-comment-escape.
- Regexp context literals: lisp/nelisp-stdlib-regexp.el and lisp/nelisp-cc-regexp-compile.el (must give equal programs);
  test/par-regexp-context-literals. Rerun nelisp-regexp-diff-test (58/58 before the last `\{` edit).
- Closure capture: `nl_clx_open_macro_p` in nelisp-standalone-build.el keeps every binding when the body calls a macro
  not listed in `nl_clx_closed_macro_p`. Probe: probes/clo.el. Printed closures will still differ from GNU's trimmed ones.
- Command line: `--quick`, `--eval=X`, `--load=X`, `--directory=X` (`nl_cli_split_options`).
- Char-tables stored as vectors: `length`, reverse, nreverse, mapcan. string-search with raw bytes. Probes b4, b10, b11.
- File locks as filelock.c: prelude, emacs-cc-filelock-1.el, `first-change-p` and edit gate slot 21 in
  emacs-buffer-builtins.el with its native reader in nelisp-cc-fx-call-primitives.el. Not run at all.
- kill-buffer asks about the auto-save file (emacs-fileio.el, `emacs-fileio--kill-modified-p`). Not run at all.
- Coding: ASCII fast path/nocopy, check-coding-systems-region, decode-coding-region in unibyte buffers and point.
  Probe cod.el still shows: `emacs-cc-coding-4--decode-plain` signals invalid-regexp for the range \x3fff80-\x3fffff;
  coding-system-error data must be a list `(bad)`; raw-text and no-conversion must count as unable to encode non-ASCII;
  decoded text in unibyte buffers lacks GNU's charset properties. The prelude comment near line 11846 is out of date.

## Open failures and causes
- After a failing test ERT aborts with void-variable `--cl-block-error--` (closure capture, above); this explains many "crash" rows.
- `cl-type-of` says emacs-window / emacs-window-configuration (prelude ~9700), so cl-prin1 of a window fails in backtraces.
- Detection of non-UTF-8 files differs (probe codf.el, 514 lines): a port of coding.c detect_coding is missing.
- eval: condition-case with a non-symbol variable, error object identity, batch backtrace format; keymap menu names with
  spaces/case; labeled narrowing; floor of big ints; NaN reading; format of bignums; process, sqlite, font, image, json.
- Threads are not provided (36 counted tests); subrs and frames are conses; windows etc. are recordp. None of this is in
  docs/divergences/known-defects.md yet.

## Exact next step
1. `bash tools/regen-native-pins.sh`: native files changed after its last run.
2. Build (about 35 min in this container) and bake, then run the par rows above plus par-buffer-autosaved-state,
   par-read-key-sequence, par-ops1-kbd-macro and par-keymap-menu-spellings (the last two not rechecked on a merged build).
3. Split or amend nothing that is pushed; run gnu-test-run.py again and update the table.
Not run yet: the make gates of the task, tools/ai/preflight.sh.

## Commands that worked
- `make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1`; copy nelisp-dynamic with
  .cold and .cold.digest to target/nelisp.
- `make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. NELISP_BIN=target/nelisp BUILD_DIR=build NEMACS_BOOTSTRAP_BUNDLE=build/nemacs-bootstrap.el NEMACS_RUNTIME_DUMP=build/nemacs-runtime.dump NELISP_BOOTSTRAP_VENDOR_DIR= "EMACS=emacs --batch"`
- `python3 tools/ai/gnu-test-run.py --only runtime --jobs 4 --failures ...` (about 5 min; --help for the paths).
- handoff-gnutest1/bin: `cmpb FILE [sources]` GNU against runtime (`cmpin` with stdin), `tf` failure reasons,
  `defs.py FILE NAME...` extracts guarded defs so they can be loaded over a dump. Paths in them are of this container.

## Traps
- Bake needs `EMACS="emacs --batch"`. Give GNU probes a timeout and `</dev/null`, the runtime too: it now reads stdin.
- Loading a source over a dump does not redefine names inside `(unless (fboundp ...))`; use defs.py.
- MCP defs-index-rebuild times out, `anvil-call defs-index-rebuild` works; nested-defun-read misses defs inside when/unless.
