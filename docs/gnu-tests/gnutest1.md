# GNU Emacs test suite on the runtime, part gnutest1 (test/src)

Written by `tools/ai/gnu-test-run.py`. "counted": tests that pass on GNU batch here.

**Counted 1272, of these passing here 1137.**

Before (merge of `lane/cloud-base-r188c`, 2026-12-26): 941 of 1272.

| file | GNU tests | GNU pass | GNU fail | GNU skip | GNU xfail | GNU crash/timeout | here tests | here pass | here fail | here skip | here xfail | here crash/timeout | counted | counted passing here |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| src/alloc-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 |
| src/buffer-tests.el | 407 | 406 | 0 | 1 | 0 | - | 407 | 401 | 5 | 1 | 0 | - | 406 | 401 |
| src/callint-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 |
| src/callproc-tests.el | 3 | 1 | 0 | 2 | 0 | - | 3 | 1 | 0 | 2 | 0 | - | 1 | 1 |
| src/casefiddle-tests.el | 11 | 10 | 0 | 1 | 0 | - | 11 | 10 | 0 | 1 | 0 | - | 10 | 10 |
| src/character-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 |
| src/charset-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 |
| src/chartab-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 |
| src/cmds-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 |
| src/coding-tests.el | 9 | 9 | 0 | 0 | 0 | - | 9 | 5 | 4 | 0 | 0 | - | 9 | 5 |
| src/comp-tests.el | 0 | 0 | 0 | 0 | 0 | - | 0 | 0 | 0 | 0 | 0 | does not load (exit 1) | 0 | 0 |
| src/data-tests.el | 62 | 62 | 0 | 0 | 0 | - | 62 | 54 | 7 | 0 | 1 | - | 62 | 54 |
| src/decompress-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 |
| src/doc-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 |
| src/editfns-tests.el | 32 | 32 | 0 | 0 | 0 | - | 32 | 31 | 1 | 0 | 0 | - | 32 | 31 |
| src/emacs-module-tests.el | 0 | 0 | 0 | 0 | 0 | does not load (exit 255) | 0 | 0 | 0 | 0 | 0 | does not load (exit 1) | 0 | 0 |
| src/emacs-tests.el | 7 | 4 | 0 | 3 | 0 | - | 7 | 0 | 0 | 7 | 0 | - | 4 | 0 |
| src/eval-tests.el | 27 | 27 | 0 | 0 | 0 | - | 27 | 17 | 8 | 0 | 0 | 1 crash 1 timeout | 27 | 17 |
| src/fileio-tests.el | 19 | 15 | 0 | 4 | 0 | - | 19 | 12 | 2 | 4 | 0 | 1 crash | 15 | 12 |
| src/filelock-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 5 | 1 | 0 | 0 | - | 6 | 5 |
| src/floatfns-tests.el | 29 | 29 | 0 | 0 | 0 | - | 29 | 28 | 1 | 0 | 0 | - | 29 | 28 |
| src/fns-tests.el | 95 | 93 | 0 | 2 | 0 | - | 95 | 84 | 3 | 6 | 0 | 2 timeout | 93 | 84 |
| src/font-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 0 | 2 | 0 | 0 | - | 2 | 0 |
| src/image-tests.el | 5 | 3 | 0 | 2 | 0 | - | 5 | 3 | 1 | 1 | 0 | - | 3 | 2 |
| src/indent-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 2 | 1 | 0 | 0 | - | 3 | 2 |
| src/inotify-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 0 | 0 | 3 | 0 | - | 3 | 0 |
| src/json-tests.el | 25 | 25 | 0 | 0 | 0 | - | 25 | 25 | 0 | 0 | 0 | - | 25 | 25 |
| src/keyboard-tests.el | 25 | 25 | 0 | 0 | 0 | - | 25 | 24 | 1 | 0 | 0 | - | 25 | 24 |
| src/keymap-tests.el | 47 | 47 | 0 | 0 | 0 | - | 47 | 45 | 2 | 0 | 0 | - | 47 | 45 |
| src/lcms-tests.el | 6 | 0 | 0 | 6 | 0 | - | 6 | 0 | 0 | 6 | 0 | - | 0 | 0 |
| src/lread-tests.el | 55 | 55 | 0 | 0 | 0 | - | 55 | 52 | 3 | 0 | 0 | - | 55 | 52 |
| src/marker-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 |
| src/minibuf-tests.el | 65 | 65 | 0 | 0 | 0 | - | 65 | 64 | 1 | 0 | 0 | - | 65 | 64 |
| src/print-tests.el | 48 | 45 | 0 | 0 | 3 | - | 48 | 29 | 12 | 0 | 3 | 4 timeout | 45 | 29 |
| src/process-tests.el | 39 | 32 | 0 | 7 | 0 | - | 39 | 18 | 10 | 10 | 0 | 1 timeout | 32 | 18 |
| src/profiler-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 0 | 2 | 0 | 0 | - | 2 | 0 |
| src/regex-emacs-tests.el | 34 | 34 | 0 | 0 | 0 | - | 34 | 34 | 0 | 0 | 0 | - | 34 | 34 |
| src/search-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 |
| src/sqlite-tests.el | 13 | 13 | 0 | 0 | 0 | - | 13 | 9 | 4 | 0 | 0 | - | 13 | 9 |
| src/syntax-tests.el | 100 | 100 | 0 | 0 | 0 | - | 100 | 100 | 0 | 0 | 0 | - | 100 | 100 |
| src/terminal-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 0 | 1 | 0 | 0 | - | 1 | 0 |
| src/textprop-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 |
| src/thread-tests.el | 38 | 38 | 0 | 0 | 0 | - | 38 | 2 | 0 | 36 | 0 | - | 38 | 2 |
| src/timefns-tests.el | 16 | 16 | 0 | 0 | 0 | - | 16 | 16 | 0 | 0 | 0 | - | 16 | 16 |
| src/treesit-tests.el | 40 | 5 | 0 | 35 | 0 | - | 40 | 5 | 3 | 32 | 0 | - | 5 | 5 |
| src/undo-tests.el | 19 | 19 | 0 | 0 | 0 | - | 19 | 19 | 0 | 0 | 0 | - | 19 | 19 |
| src/xdisp-tests.el | 11 | 10 | 0 | 1 | 0 | - | 11 | 10 | 0 | 1 | 0 | - | 10 | 10 |
| src/xfaces-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 2 | 1 | 0 | 0 | - | 3 | 2 |
| src/xml-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 0 | 1 | 0 | 0 | - | 1 | 0 |
| **total** | 1339 | 1272 | 0 | 64 | 3 |  | 1339 | 1138 | 77 | 110 | 4 |  | 1272 | 1137 |

## Counted tests that do not pass here

- `src/buffer-tests.el` `overlay-modification-hooks`: fail
- `src/buffer-tests.el` `test-kill-buffer-auto-save-default`: fail
- `src/buffer-tests.el` `test-kill-buffer-auto-save-delete-no`: fail
- `src/buffer-tests.el` `test-kill-buffer-auto-save-delete-yes`: fail
- `src/buffer-tests.el` `test-labeled-narrowing`: fail
- `src/coding-tests.el` `coding-check-coding-systems-region`: fail
- `src/coding-tests.el` `ert-test-coding-binary`: fail
- `src/coding-tests.el` `ert-test-coding-latin`: fail
- `src/coding-tests.el` `ert-test-coding-prefer-utf-8`: fail
- `src/data-tests.el` `binding-test-defvar-bool`: fail
- `src/data-tests.el` `binding-test-makunbound-built-in`: fail
- `src/data-tests.el` `binding-test-toplevel-values`: fail
- `src/data-tests.el` `data-tests--cl-type-of`: fail
- `src/data-tests.el` `data-tests--set-default-per-buffer`: xfail
- `src/data-tests.el` `data-tests-ash-lsh`: fail
- `src/data-tests.el` `data-tests-local-variable-watchers`: fail
- `src/data-tests.el` `data-tests-per-buffer-var-predicates`: fail
- `src/editfns-tests.el` `delete-region-undo-markers-2`: fail
- `src/emacs-tests.el` `emacs-tests/seccomp/absent-file`: skip
- `src/emacs-tests.el` `emacs-tests/seccomp/empty-file`: skip
- `src/emacs-tests.el` `emacs-tests/seccomp/file-too-large`: skip
- `src/emacs-tests.el` `emacs-tests/seccomp/invalid-file-size`: skip
- `src/eval-tests.el` `eval-bad-specbind`: fail
- `src/eval-tests.el` `eval-tests--bug24673`: fail
- `src/eval-tests.el` `eval-tests--bugs-24912-and-24913`: crash 2
- `src/eval-tests.el` `eval-tests--error-id`: fail
- `src/eval-tests.el` `eval-tests--handler-bind`: fail
- `src/eval-tests.el` `eval-tests--internal-delete-indirect-variable`: fail
- `src/eval-tests.el` `eval-tests--let-with-circular-defs`: timeout
- `src/eval-tests.el` `eval-tests/backtrace-in-batch-mode`: fail
- `src/eval-tests.el` `eval-tests/backtrace-in-batch-mode/inhibit`: fail
- `src/eval-tests.el` `eval-tests/funcall-with-delayed-message`: fail
- `src/fileio-tests.el` `fileio-tests--circular-after-insert-file-functions`: fail
- `src/fileio-tests.el` `fileio-tests--non-regular-insert`: crash 88
- `src/fileio-tests.el` `fileio-tests--odd-symlink-chars`: fail
- `src/filelock-tests.el` `filelock-tests-detect-external-change`: fail
- `src/floatfns-tests.el` `big-round`: fail
- `src/fns-tests.el` `fns-concat`: timeout
- `src/fns-tests.el` `fns-tests-length`: fail
- `src/fns-tests.el` `fns-tests-weak-and-removal`: skip
- `src/fns-tests.el` `fns-tests-weak-key-removal`: skip
- `src/fns-tests.el` `fns-tests-weak-or-removal`: skip
- `src/fns-tests.el` `fns-tests-weak-value-removal`: skip
- `src/fns-tests.el` `fns-value<-symbol-with-pos`: fail
- `src/fns-tests.el` `test-nthcdr-circular`: timeout
- `src/fns-tests.el` `test-secure-hash`: fail
- `src/font-tests.el` `font-parse-tests`: fail
- `src/font-tests.el` `font-parse-xlfd-test`: fail
- `src/image-tests.el` `image-tests-image-metadata/error-on-nongraphical-display`: fail
- `src/indent-tests.el` `indent-tests-move-to-column-invis-between-tabs`: fail
- `src/inotify-tests.el` `inotify-file-watch-simple`: skip
- `src/inotify-tests.el` `inotify-file-watch-stop-delivery`: skip
- `src/inotify-tests.el` `inotify-valid-p-simple`: skip
- `src/keyboard-tests.el` `keyboard-sigint-to-quit`: fail
- `src/keymap-tests.el` `keymap-lookup-key/mixed-case-multibyte`: fail
- `src/keymap-tests.el` `keymap-lookup-keymap/with-spaces-multibyte`: fail
- `src/lread-tests.el` `lread-force-load-doc-strings`: fail
- `src/lread-tests.el` `lread-misc`: fail
- `src/lread-tests.el` `lread-tests--unescaped-char-literals`: fail
- `src/minibuf-tests.el` `test-inhibit-interaction`: fail
- `src/print-tests.el` `error-message-string-circular`: timeout
- `src/print-tests.el` `error-message-string-circular-cl-print`: timeout
- `src/print-tests.el` `print-charset-text-property-default`: fail
- `src/print-tests.el` `print-circle-2-cl-print`: timeout
- `src/print-tests.el` `print-circle-cl-print`: timeout
- `src/print-tests.el` `print-deeply-nested`: fail
- `src/print-tests.el` `print-read-roundtrip`: fail
- `src/print-tests.el` `print-read-roundtrip-cl-print`: fail
- `src/print-tests.el` `print-tests-1-cl-print`: fail
- `src/print-tests.el` `print-tests-2-cl-print`: fail
- `src/print-tests.el` `print-tests-4`: fail
- `src/print-tests.el` `print-tests-print-gensym-cl-print`: fail
- `src/print-tests.el` `print-tests-strings`: fail
- `src/print-tests.el` `print-tests-strings-cl-print`: fail
- `src/print-tests.el` `print-unibyte-symbols`: fail
- `src/print-tests.el` `terpri`: fail
- `src/process-tests.el` `make-process/connection-type/in-pty`: fail
- `src/process-tests.el` `make-process/connection-type/out-pty`: fail
- `src/process-tests.el` `make-process/connection-type/out-pty-with-stderr-buffer`: fail
- `src/process-tests.el` `make-process/connection-type/pipe-2`: fail
- `src/process-tests.el` `make-process/connection-type/pty`: fail
- `src/process-tests.el` `make-process/connection-type/pty-2`: fail
- `src/process-tests.el` `make-process/connection-type/pty-with-stderr-buffer`: fail
- `src/process-tests.el` `process-test-make-pipe-process-no-buffer`: fail
- `src/process-tests.el` `process-test-stderr-filter`: fail
- `src/process-tests.el` `process-tests/fd-setsize-no-crash/make-network-process`: skip
- `src/process-tests.el` `process-tests/fd-setsize-no-crash/make-serial-process`: fail
- `src/process-tests.el` `process-tests/multiple-threads-waiting`: timeout
- `src/process-tests.el` `process-tests/sentinel-called`: skip
- `src/process-tests.el` `process-tests/sentinel-with-multiple-processes`: skip
- `src/profiler-tests.el` `profiler-tests-cpu-profiler`: fail
- `src/profiler-tests.el` `profiler-tests-memory-profiler`: fail
- `src/sqlite-tests.el` `sqlite-blob`: fail
- `src/sqlite-tests.el` `sqlite-load-extension`: fail
- `src/sqlite-tests.el` `sqlite-returning`: fail
- `src/sqlite-tests.el` `sqlite-select`: fail
- `src/terminal-tests.el` `frame-initial-p`: fail
- `src/thread-tests.el` `thread-buffer-disposition-nil`: skip
- `src/thread-tests.el` `thread-buffer-disposition-silently`: skip
- `src/thread-tests.el` `thread-buffer-disposition-t`: skip
- `src/thread-tests.el` `thread-set-buffer-disposition`: skip
- `src/thread-tests.el` `thread-set-buffer-disposition-main-thread`: skip
- `src/thread-tests.el` `threads-all-threads`: skip
- `src/thread-tests.el` `threads-basic`: skip
- `src/thread-tests.el` `threads-condvar-mutex`: skip
- `src/thread-tests.el` `threads-condvar-name`: skip
- `src/thread-tests.el` `threads-condvar-name-2`: skip
- `src/thread-tests.el` `threads-condvar-type`: skip
- `src/thread-tests.el` `threads-condvar-wait`: skip
- `src/thread-tests.el` `threads-condvarp`: skip
- `src/thread-tests.el` `threads-condvarp-2`: skip
- `src/thread-tests.el` `threads-errors`: skip
- `src/thread-tests.el` `threads-io-switch`: skip
- `src/thread-tests.el` `threads-is-one`: skip
- `src/thread-tests.el` `threads-join`: skip
- `src/thread-tests.el` `threads-join-error`: skip
- `src/thread-tests.el` `threads-join-self`: skip
- `src/thread-tests.el` `threads-let-binding`: skip
- `src/thread-tests.el` `threads-live`: skip
- `src/thread-tests.el` `threads-main-thread`: skip
- `src/thread-tests.el` `threads-mutex-contention`: skip
- `src/thread-tests.el` `threads-mutex-lock-unlock`: skip
- `src/thread-tests.el` `threads-mutex-recursive`: skip
- `src/thread-tests.el` `threads-mutex-signal`: skip
- `src/thread-tests.el` `threads-mutex-type`: skip
- `src/thread-tests.el` `threads-mutexp`: skip
- `src/thread-tests.el` `threads-mutexp-2`: skip
- `src/thread-tests.el` `threads-name`: skip
- `src/thread-tests.el` `threads-signal-early`: skip
- `src/thread-tests.el` `threads-signal-main-thread`: skip
- `src/thread-tests.el` `threads-sticky-point`: skip
- `src/thread-tests.el` `threads-threadp`: skip
- `src/thread-tests.el` `threads-type`: skip
- `src/xfaces-tests.el` `xfaces-internal-color-values-from-color-spec`: fail
- `src/xml-tests.el` `libxml-tests`: fail
