# GNU Emacs test suite on the runtime, part gnutest1 (test/src)

Written by `tools/ai/gnu-test-run.py`. "counted": tests that pass on GNU batch here.

**Counted 1272, of these passing here 941.**

Before (merge of `lane/cloud-base-r188c`, 2026-12-26): 941 of 1272. This table is that run.

| file | GNU tests | GNU pass | GNU fail | GNU skip | GNU xfail | GNU crash/timeout | here tests | here pass | here fail | here skip | here xfail | here crash/timeout | counted | counted passing here |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| src/alloc-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 |
| src/buffer-tests.el | 407 | 406 | 0 | 1 | 0 | - | 407 | 393 | 13 | 1 | 0 | - | 406 | 393 |
| src/callint-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 0 | 2 | 0 | 0 | 2 crash | 4 | 0 |
| src/callproc-tests.el | 3 | 1 | 0 | 2 | 0 | - | 3 | 1 | 0 | 1 | 0 | 1 crash | 1 | 1 |
| src/casefiddle-tests.el | 11 | 10 | 0 | 1 | 0 | - | 11 | 9 | 0 | 1 | 0 | 1 timeout | 10 | 9 |
| src/character-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 |
| src/charset-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 |
| src/chartab-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 |
| src/cmds-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 |
| src/coding-tests.el | 9 | 9 | 0 | 0 | 0 | - | 9 | 0 | 5 | 0 | 0 | 4 crash | 9 | 0 |
| src/comp-tests.el | 0 | 0 | 0 | 0 | 0 | - | 0 | 0 | 0 | 0 | 0 | does not load (exit 1) | 0 | 0 |
| src/data-tests.el | 62 | 62 | 0 | 0 | 0 | - | 62 | 51 | 8 | 0 | 1 | 2 crash | 62 | 51 |
| src/decompress-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 |
| src/doc-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 |
| src/editfns-tests.el | 32 | 32 | 0 | 0 | 0 | - | 32 | 26 | 4 | 0 | 0 | 2 crash | 32 | 26 |
| src/emacs-module-tests.el | 0 | 0 | 0 | 0 | 0 | does not load (exit 255) | 0 | 0 | 0 | 0 | 0 | does not load (exit 1) | 0 | 0 |
| src/emacs-tests.el | 7 | 4 | 0 | 3 | 0 | - | 7 | 0 | 0 | 4 | 0 | 3 crash | 4 | 0 |
| src/eval-tests.el | 27 | 27 | 0 | 0 | 0 | - | 27 | 14 | 8 | 0 | 0 | 4 crash 1 timeout | 27 | 14 |
| src/fileio-tests.el | 19 | 15 | 0 | 4 | 0 | - | 19 | 8 | 2 | 3 | 0 | 6 crash | 15 | 8 |
| src/filelock-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 0 | 3 | 0 | 0 | 3 crash | 6 | 0 |
| src/floatfns-tests.el | 29 | 29 | 0 | 0 | 0 | - | 29 | 27 | 1 | 0 | 0 | 1 crash | 29 | 27 |
| src/fns-tests.el | 95 | 93 | 0 | 2 | 0 | - | 0 | 0 | 0 | 0 | 0 | does not load (exit 1) | 93 | 0 |
| src/font-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 0 | 1 | 0 | 0 | 1 crash | 2 | 0 |
| src/image-tests.el | 5 | 3 | 0 | 2 | 0 | - | 5 | 1 | 1 | 1 | 0 | 2 crash | 3 | 1 |
| src/indent-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 2 | 1 | 0 | 0 | - | 3 | 2 |
| src/inotify-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 0 | 0 | 2 | 0 | 1 crash | 3 | 0 |
| src/json-tests.el | 25 | 25 | 0 | 0 | 0 | - | 25 | 25 | 0 | 0 | 0 | - | 25 | 25 |
| src/keyboard-tests.el | 25 | 25 | 0 | 0 | 0 | - | 25 | 10 | 10 | 0 | 0 | 5 crash | 25 | 10 |
| src/keymap-tests.el | 47 | 47 | 0 | 0 | 0 | - | 47 | 40 | 7 | 0 | 0 | - | 47 | 40 |
| src/lcms-tests.el | 6 | 0 | 0 | 6 | 0 | - | 6 | 0 | 0 | 3 | 0 | 3 crash | 0 | 0 |
| src/lread-tests.el | 55 | 55 | 0 | 0 | 0 | - | 55 | 52 | 3 | 0 | 0 | - | 55 | 52 |
| src/marker-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 |
| src/minibuf-tests.el | 65 | 65 | 0 | 0 | 0 | - | 65 | 64 | 1 | 0 | 0 | - | 65 | 64 |
| src/print-tests.el | 48 | 45 | 0 | 0 | 3 | - | 0 | 0 | 0 | 0 | 0 | timeout while loading | 45 | 0 |
| src/process-tests.el | 39 | 32 | 0 | 7 | 0 | - | 39 | 9 | 9 | 6 | 0 | 14 crash 1 timeout | 32 | 9 |
| src/profiler-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 0 | 1 | 0 | 0 | 1 crash | 2 | 0 |
| src/regex-emacs-tests.el | 34 | 34 | 0 | 0 | 0 | - | 34 | 31 | 3 | 0 | 0 | - | 34 | 31 |
| src/search-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 |
| src/sqlite-tests.el | 13 | 13 | 0 | 0 | 0 | - | 13 | 7 | 3 | 0 | 0 | 3 crash | 13 | 7 |
| src/syntax-tests.el | 100 | 100 | 0 | 0 | 0 | - | 100 | 95 | 5 | 0 | 0 | - | 100 | 95 |
| src/terminal-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 0 | 1 | 0 | 0 | - | 1 | 0 |
| src/textprop-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 |
| src/thread-tests.el | 38 | 38 | 0 | 0 | 0 | - | 38 | 2 | 0 | 18 | 0 | 18 crash | 38 | 2 |
| src/timefns-tests.el | 16 | 16 | 0 | 0 | 0 | - | 16 | 16 | 0 | 0 | 0 | - | 16 | 16 |
| src/treesit-tests.el | 40 | 5 | 0 | 35 | 0 | - | 40 | 4 | 1 | 17 | 0 | 18 crash | 5 | 4 |
| src/undo-tests.el | 19 | 19 | 0 | 0 | 0 | - | 19 | 17 | 2 | 0 | 0 | - | 19 | 17 |
| src/xdisp-tests.el | 11 | 10 | 0 | 1 | 0 | - | 11 | 9 | 0 | 1 | 0 | 1 crash | 10 | 9 |
| src/xfaces-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 1 | 1 | 0 | 0 | 1 crash | 3 | 1 |
| src/xml-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 0 | 1 | 0 | 0 | - | 1 | 0 |
| **total** | 1339 | 1272 | 0 | 64 | 3 |  | 1196 | 941 | 97 | 58 | 1 |  | 1272 | 941 |

## Counted tests that do not pass here

- `src/buffer-tests.el` `buffer-tests--overlays-indirect-bug58928`: fail
- `src/buffer-tests.el` `overlay-modification-hooks`: fail
- `src/buffer-tests.el` `test-buffer-modifications`: fail
- `src/buffer-tests.el` `test-buffer-swap-text-1`: fail
- `src/buffer-tests.el` `test-buffer-swap-text-2`: fail
- `src/buffer-tests.el` `test-kill-buffer-auto-save-default`: fail
- `src/buffer-tests.el` `test-kill-buffer-auto-save-delete-no`: fail
- `src/buffer-tests.el` `test-kill-buffer-auto-save-delete-yes`: fail
- `src/buffer-tests.el` `test-labeled-narrowing`: fail
- `src/buffer-tests.el` `test-make-indirect-buffer-1`: fail
- `src/buffer-tests.el` `test-overlay-multibyte-transition-1`: fail
- `src/buffer-tests.el` `test-overlay-multibyte-transition-2`: fail
- `src/buffer-tests.el` `test-restore-buffer-modified-p`: fail
- `src/callint-tests.el` `call-interactively-prune-command-history`: fail
- `src/callint-tests.el` `call-interactively/embedded-nulls`: crash 2
- `src/callint-tests.el` `call-interactively/incomplete-multibyte-sequence`: fail
- `src/callint-tests.el` `test-interactive-args`: crash 2
- `src/casefiddle-tests.el` `casefiddle-invalid-region-extract-function`: timeout
- `src/coding-tests.el` `coding-check-coding-systems-region`: fail
- `src/coding-tests.el` `coding-nocopy-ascii`: crash 2
- `src/coding-tests.el` `coding-nocopy-trivial`: fail
- `src/coding-tests.el` `ert-test-coding-ascii`: crash 2
- `src/coding-tests.el` `ert-test-coding-binary`: fail
- `src/coding-tests.el` `ert-test-coding-bogus-coding-systems`: crash 2
- `src/coding-tests.el` `ert-test-coding-latin`: fail
- `src/coding-tests.el` `ert-test-coding-prefer-utf-8`: crash 2
- `src/coding-tests.el` `ert-test-unibyte-buffer-dos-eol-decode`: fail
- `src/data-tests.el` `binding-test-defvar-bool`: fail
- `src/data-tests.el` `binding-test-defvar-in-let`: crash 2
- `src/data-tests.el` `binding-test-makunbound-built-in`: fail
- `src/data-tests.el` `binding-test-manual`: crash 2
- `src/data-tests.el` `binding-test-toplevel-values`: fail
- `src/data-tests.el` `data-tests--cl-type-of`: fail
- `src/data-tests.el` `data-tests--set-default-per-buffer`: xfail
- `src/data-tests.el` `data-tests-ash-lsh`: fail
- `src/data-tests.el` `data-tests-local-variable-watchers`: fail
- `src/data-tests.el` `data-tests-make-local-forwarded-var`: fail
- `src/data-tests.el` `data-tests-per-buffer-var-predicates`: fail
- `src/editfns-tests.el` `delete-region-undo-markers-2`: fail
- `src/editfns-tests.el` `editfns-tests--before/after-change-functions`: crash 2
- `src/editfns-tests.el` `editfns-tests--insert-via-replace`: fail
- `src/editfns-tests.el` `editfns-tests--replace-region`: crash 2
- `src/editfns-tests.el` `format-bignum`: fail
- `src/editfns-tests.el` `format-properties`: fail
- `src/emacs-tests.el` `emacs-tests/seccomp/absent-file`: crash 2
- `src/emacs-tests.el` `emacs-tests/seccomp/empty-file`: crash 2
- `src/emacs-tests.el` `emacs-tests/seccomp/file-too-large`: skip
- `src/emacs-tests.el` `emacs-tests/seccomp/invalid-file-size`: skip
- `src/eval-tests.el` `eval-bad-specbind`: fail
- `src/eval-tests.el` `eval-test--bug62419`: crash 2
- `src/eval-tests.el` `eval-tests--bug24673`: fail
- `src/eval-tests.el` `eval-tests--bugs-24912-and-24913`: crash 2
- `src/eval-tests.el` `eval-tests--error-id`: fail
- `src/eval-tests.el` `eval-tests--handler-bind`: crash 2
- `src/eval-tests.el` `eval-tests--internal-delete-indirect-variable`: fail
- `src/eval-tests.el` `eval-tests--let*--integer`: crash 2
- `src/eval-tests.el` `eval-tests--let-with-circular-defs`: timeout
- `src/eval-tests.el` `eval-tests/backtrace-in-batch-mode`: fail
- `src/eval-tests.el` `eval-tests/backtrace-in-batch-mode/demoted-errors`: fail
- `src/eval-tests.el` `eval-tests/backtrace-in-batch-mode/inhibit`: fail
- `src/eval-tests.el` `eval-tests/funcall-with-delayed-message`: fail
- `src/fileio-tests.el` `fileio-tests--circular-after-insert-file-functions`: fail
- `src/fileio-tests.el` `fileio-tests--directory-file-name`: crash 2
- `src/fileio-tests.el` `fileio-tests--expand-file-name-null-bytes`: crash 2
- `src/fileio-tests.el` `fileio-tests--insert-file-contents-supersession`: crash 2
- `src/fileio-tests.el` `fileio-tests--non-regular-insert`: crash 88
- `src/fileio-tests.el` `fileio-tests--odd-symlink-chars`: fail
- `src/fileio-tests.el` `fileio-tests--read-directory`: crash 2
- `src/filelock-tests.el` `filelock-tests-detect-external-change`: fail
- `src/filelock-tests.el` `filelock-tests-file-locked-p-spoiled`: crash 2
- `src/filelock-tests.el` `filelock-tests-kill-buffer-spoiled`: fail
- `src/filelock-tests.el` `filelock-tests-lock-spoiled`: crash 2
- `src/filelock-tests.el` `filelock-tests-lock-unlock-no-errors`: fail
- `src/filelock-tests.el` `filelock-tests-unlock-spoiled`: crash 2
- `src/floatfns-tests.el` `big-round`: fail
- `src/floatfns-tests.el` `bignum-abs`: crash 2
- `src/fns-tests.el` `fns--copy-alist`: file not loaded
- `src/fns-tests.el` `fns--define-hash-table-test`: file not loaded
- `src/fns-tests.el` `fns--string-to-unibyte-multibyte`: file not loaded
- `src/fns-tests.el` `fns--take-ntake`: file not loaded
- `src/fns-tests.el` `fns-append`: file not loaded
- `src/fns-tests.el` `fns-concat`: file not loaded
- `src/fns-tests.el` `fns-test-base64url-encode-region`: file not loaded
- `src/fns-tests.el` `fns-test-base64url-encode-string`: file not loaded
- `src/fns-tests.el` `fns-tests-base64-decode-string`: file not loaded
- `src/fns-tests.el` `fns-tests-base64-encode-region`: file not loaded
- `src/fns-tests.el` `fns-tests-base64-encode-string`: file not loaded
- `src/fns-tests.el` `fns-tests-compare-strings`: file not loaded
- `src/fns-tests.el` `fns-tests-equal-including-properties`: file not loaded
- `src/fns-tests.el` `fns-tests-equal-including-properties/string-prop-vals`: file not loaded
- `src/fns-tests.el` `fns-tests-equal-symbols-with-position`: file not loaded
- `src/fns-tests.el` `fns-tests-equality-nan`: file not loaded
- `src/fns-tests.el` `fns-tests-func-arity`: file not loaded
- `src/fns-tests.el` `fns-tests-hash-buffer`: file not loaded
- `src/fns-tests.el` `fns-tests-hash-table-weakness`: file not loaded
- `src/fns-tests.el` `fns-tests-identity`: file not loaded
- `src/fns-tests.el` `fns-tests-length`: file not loaded
- `src/fns-tests.el` `fns-tests-mapcan`: file not loaded
- `src/fns-tests.el` `fns-tests-mapconcat`: file not loaded
- `src/fns-tests.el` `fns-tests-nreverse`: file not loaded
- `src/fns-tests.el` `fns-tests-nreverse-bool-vector`: file not loaded
- `src/fns-tests.el` `fns-tests-puthash-weak`: file not loaded
- `src/fns-tests.el` `fns-tests-random`: file not loaded
- `src/fns-tests.el` `fns-tests-reverse`: file not loaded
- `src/fns-tests.el` `fns-tests-reverse-bool-vector`: file not loaded
- `src/fns-tests.el` `fns-tests-safe-length`: file not loaded
- `src/fns-tests.el` `fns-tests-sort`: file not loaded
- `src/fns-tests.el` `fns-tests-sort-gc`: file not loaded
- `src/fns-tests.el` `fns-tests-sort-kw`: file not loaded
- `src/fns-tests.el` `fns-tests-string-bytes`: file not loaded
- `src/fns-tests.el` `fns-tests-string-lessp`: file not loaded
- `src/fns-tests.el` `fns-tests-string-version-lessp`: file not loaded
- `src/fns-tests.el` `fns-tests-weak-and-removal`: file not loaded
- `src/fns-tests.el` `fns-tests-weak-key-removal`: file not loaded
- `src/fns-tests.el` `fns-tests-weak-or-removal`: file not loaded
- `src/fns-tests.el` `fns-tests-weak-value-removal`: file not loaded
- `src/fns-tests.el` `fns-value<-bool-vector`: file not loaded
- `src/fns-tests.el` `fns-value<-circle`: file not loaded
- `src/fns-tests.el` `fns-value<-ordered`: file not loaded
- `src/fns-tests.el` `fns-value<-symbol-with-pos`: file not loaded
- `src/fns-tests.el` `fns-value<-type-mismatch`: file not loaded
- `src/fns-tests.el` `fns-value<-unordered`: file not loaded
- `src/fns-tests.el` `fns-vconcat`: file not loaded
- `src/fns-tests.el` `length-equals-tests`: file not loaded
- `src/fns-tests.el` `object-intervals`: file not loaded
- `src/fns-tests.el` `plist-get/odd-number-of-elements`: file not loaded
- `src/fns-tests.el` `plist-member/improper-list`: file not loaded
- `src/fns-tests.el` `plist-put/odd-number-of-elements`: file not loaded
- `src/fns-tests.el` `string-search`: file not loaded
- `src/fns-tests.el` `test-assoc-testfn`: file not loaded
- `src/fns-tests.el` `test-bignum-eql`: file not loaded
- `src/fns-tests.el` `test-bignum-hash`: file not loaded
- `src/fns-tests.el` `test-buffer-line-stats-gap`: file not loaded
- `src/fns-tests.el` `test-buffer-line-stats-nogap`: file not loaded
- `src/fns-tests.el` `test-clrhash`: file not loaded
- `src/fns-tests.el` `test-copy-hash-table`: file not loaded
- `src/fns-tests.el` `test-cycle-assoc`: file not loaded
- `src/fns-tests.el` `test-cycle-assq`: file not loaded
- `src/fns-tests.el` `test-cycle-delete`: file not loaded
- `src/fns-tests.el` `test-cycle-delq`: file not loaded
- `src/fns-tests.el` `test-cycle-equal`: file not loaded
- `src/fns-tests.el` `test-cycle-length`: file not loaded
- `src/fns-tests.el` `test-cycle-member`: file not loaded
- `src/fns-tests.el` `test-cycle-memq`: file not loaded
- `src/fns-tests.el` `test-cycle-memql`: file not loaded
- `src/fns-tests.el` `test-cycle-nconc`: file not loaded
- `src/fns-tests.el` `test-cycle-plist-get`: file not loaded
- `src/fns-tests.el` `test-cycle-plist-member`: file not loaded
- `src/fns-tests.el` `test-cycle-plist-put`: file not loaded
- `src/fns-tests.el` `test-cycle-rassoc`: file not loaded
- `src/fns-tests.el` `test-cycle-rassq`: file not loaded
- `src/fns-tests.el` `test-cycle-reverse`: file not loaded
- `src/fns-tests.el` `test-cycle-safe-length`: file not loaded
- `src/fns-tests.el` `test-hash-function-that-mutates-hash-table`: file not loaded
- `src/fns-tests.el` `test-hash-table`: file not loaded
- `src/fns-tests.el` `test-hash-table-count`: file not loaded
- `src/fns-tests.el` `test-hash-table-p`: file not loaded
- `src/fns-tests.el` `test-hash-table-wrong-keywords`: file not loaded
- `src/fns-tests.el` `test-line-number-at-position`: file not loaded
- `src/fns-tests.el` `test-maphash`: file not loaded
- `src/fns-tests.el` `test-nthcdr-circular`: file not loaded
- `src/fns-tests.el` `test-nthcdr-simple`: file not loaded
- `src/fns-tests.el` `test-plist`: file not loaded
- `src/fns-tests.el` `test-proper-list-p`: file not loaded
- `src/fns-tests.el` `test-remhash`: file not loaded
- `src/fns-tests.el` `test-secure-hash`: file not loaded
- `src/fns-tests.el` `test-string-distance`: file not loaded
- `src/fns-tests.el` `test-sxhash-equal`: file not loaded
- `src/fns-tests.el` `test-vector-delete`: file not loaded
- `src/font-tests.el` `font-parse-tests`: fail
- `src/font-tests.el` `font-parse-xlfd-test`: crash 2
- `src/image-tests.el` `image-tests-image-metadata/error-on-nongraphical-display`: fail
- `src/image-tests.el` `image-tests-image-size/error-on-nongraphical-display`: crash 2
- `src/indent-tests.el` `indent-tests-move-to-column-invis-between-tabs`: fail
- `src/inotify-tests.el` `inotify-file-watch-simple`: skip
- `src/inotify-tests.el` `inotify-file-watch-stop-delivery`: crash 2
- `src/inotify-tests.el` `inotify-valid-p-simple`: skip
- `src/keyboard-tests.el` `keyboard-sigint-to-quit`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-bound-sequence-ends-read`: crash 2
- `src/keyboard-tests.el` `keyboard-tests-rks-clicked-buffer-switch`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-decode-fires-without-binding`: crash 2
- `src/keyboard-tests.el` `keyboard-tests-rks-function-key-map`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-function-key-map-on-undefined`: crash 2
- `src/keyboard-tests.el` `keyboard-tests-rks-help-char`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-input-decode-before-function-key`: crash 2
- `src/keyboard-tests.el` `keyboard-tests-rks-key-translation-after-function-key`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-key-translation-overrides-bound-sequence`: crash 2
- `src/keyboard-tests.el` `keyboard-tests-rks-shifted-function-key-fallback`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-switch-frame-delayed`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-unbound-down-mouse-dropped`: fail
- `src/keyboard-tests.el` `keyboard-tests-rks-upcase-fallback`: fail
- `src/keyboard-tests.el` `keyboard-unread-command-events`: fail
- `src/keymap-tests.el` `keymap---get-keyelt/runs-menu-item-filter`: fail
- `src/keymap-tests.el` `keymap-lookup-key/mixed-case`: fail
- `src/keymap-tests.el` `keymap-lookup-key/mixed-case-multibyte`: fail
- `src/keymap-tests.el` `keymap-lookup-keymap/with-spaces`: fail
- `src/keymap-tests.el` `keymap-lookup-keymap/with-spaces-multibyte`: fail
- `src/keymap-tests.el` `keymap-lookup-keymap/with-spaces-multibyte-lang-env`: fail
- `src/keymap-tests.el` `keymap-test-keymaps-for-non-buffer-positions`: fail
- `src/lread-tests.el` `lread-force-load-doc-strings`: fail
- `src/lread-tests.el` `lread-misc`: fail
- `src/lread-tests.el` `lread-tests--unescaped-char-literals`: fail
- `src/minibuf-tests.el` `test-inhibit-interaction`: fail
- `src/print-tests.el` `error-message-string-circular`: file not loaded
- `src/print-tests.el` `error-message-string-circular-cl-print`: file not loaded
- `src/print-tests.el` `print-bignum`: file not loaded
- `src/print-tests.el` `print-bignum-cl-print`: file not loaded
- `src/print-tests.el` `print-charset-text-property-default`: file not loaded
- `src/print-tests.el` `print-charset-text-property-nil`: file not loaded
- `src/print-tests.el` `print-charset-text-property-t`: file not loaded
- `src/print-tests.el` `print-charset-text-property-t-cl-print`: file not loaded
- `src/print-tests.el` `print-circle`: file not loaded
- `src/print-tests.el` `print-circle-2`: file not loaded
- `src/print-tests.el` `print-circle-2-cl-print`: file not loaded
- `src/print-tests.el` `print-circle-cl-print`: file not loaded
- `src/print-tests.el` `print-circular`: file not loaded
- `src/print-tests.el` `print-deeply-nested`: file not loaded
- `src/print-tests.el` `print-hash-table-test`: file not loaded
- `src/print-tests.el` `print-hash-table-test-cl-print`: file not loaded
- `src/print-tests.el` `print-hex-backslash`: file not loaded
- `src/print-tests.el` `print-hex-backslash-cl-print`: file not loaded
- `src/print-tests.el` `print-integers-as-characters`: file not loaded
- `src/print-tests.el` `print-integers-as-characters-cl-print`: file not loaded
- `src/print-tests.el` `print-read-roundtrip`: file not loaded
- `src/print-tests.el` `print-read-roundtrip-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-1`: file not loaded
- `src/print-tests.el` `print-tests-1-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-2`: file not loaded
- `src/print-tests.el` `print-tests-2-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-3`: file not loaded
- `src/print-tests.el` `print-tests-3-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-4`: file not loaded
- `src/print-tests.el` `print-tests-4-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-5`: file not loaded
- `src/print-tests.el` `print-tests-5-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-continuous-numbering`: file not loaded
- `src/print-tests.el` `print-tests-print-gensym`: file not loaded
- `src/print-tests.el` `print-tests-print-gensym-cl-print`: file not loaded
- `src/print-tests.el` `print-tests-strings`: file not loaded
- `src/print-tests.el` `print-tests-strings-cl-print`: file not loaded
- `src/print-tests.el` `print-unibyte-symbols`: file not loaded
- `src/print-tests.el` `terpri`: file not loaded
- `src/print-tests.el` `test-dots`: file not loaded
- `src/print-tests.el` `test-prin1-overrides`: file not loaded
- `src/print-tests.el` `test-prin1-to-string-overrides`: file not loaded
- `src/print-tests.el` `test-print-number-realloc`: file not loaded
- `src/print-tests.el` `test-print-unreadable-function-buffer`: file not loaded
- `src/print-tests.el` `test-unreadable`: file not loaded
- `src/process-tests.el` `lookup-hints-specification`: fail
- `src/process-tests.el` `lookup-hints-values`: crash 2
- `src/process-tests.el` `make-process/connection-type/in-pty`: fail
- `src/process-tests.el` `make-process/connection-type/out-pty`: crash 2
- `src/process-tests.el` `make-process/connection-type/out-pty-with-stderr-buffer`: fail
- `src/process-tests.el` `make-process/connection-type/pipe`: crash 2
- `src/process-tests.el` `make-process/connection-type/pipe-2`: fail
- `src/process-tests.el` `make-process/connection-type/pty`: crash 2
- `src/process-tests.el` `make-process/connection-type/pty-2`: fail
- `src/process-tests.el` `make-process/connection-type/pty-with-stderr-buffer`: crash 2
- `src/process-tests.el` `make-process/file-handler/found`: fail
- `src/process-tests.el` `make-process/file-handler/not-found`: crash 2
- `src/process-tests.el` `make-process/stop`: fail
- `src/process-tests.el` `process-test-make-pipe-process-no-buffer`: crash 2
- `src/process-tests.el` `process-test-stderr-filter`: fail
- `src/process-tests.el` `process-tests-check-bug-74907`: crash 2
- `src/process-tests.el` `process-tests/fd-setsize-no-crash/make-network-process`: skip
- `src/process-tests.el` `process-tests/fd-setsize-no-crash/make-pipe-process`: crash 2
- `src/process-tests.el` `process-tests/fd-setsize-no-crash/make-serial-process`: fail
- `src/process-tests.el` `process-tests/multiple-threads-waiting`: crash 2
- `src/process-tests.el` `process-tests/sentinel-called`: skip
- `src/process-tests.el` `process-tests/sentinel-with-multiple-processes`: crash 2
- `src/process-tests.el` `set-process-filter-t`: timeout
- `src/profiler-tests.el` `profiler-tests-cpu-profiler`: fail
- `src/profiler-tests.el` `profiler-tests-memory-profiler`: crash 2
- `src/regex-emacs-tests.el` `regex-tests-PTESTS`: fail
- `src/regex-emacs-tests.el` `regexp-multibyte-multibyte`: fail
- `src/regex-emacs-tests.el` `regexp-multibyte-unibyte`: fail
- `src/sqlite-tests.el` `sqlite-blob`: fail
- `src/sqlite-tests.el` `sqlite-chars`: crash 2
- `src/sqlite-tests.el` `sqlite-load-extension`: fail
- `src/sqlite-tests.el` `sqlite-multiple-statements`: crash 2
- `src/sqlite-tests.el` `sqlite-returning`: fail
- `src/sqlite-tests.el` `sqlite-select`: crash 2
- `src/syntax-tests.el` `syntax-br-comments-c-f54`: fail
- `src/syntax-tests.el` `syntax-br-comments-c-f56`: fail
- `src/syntax-tests.el` `syntax-comments-c-f11`: fail
- `src/syntax-tests.el` `syntax-comments-c-f7`: fail
- `src/syntax-tests.el` `test-from-to-parse-partial-sexp`: fail
- `src/terminal-tests.el` `frame-initial-p`: fail
- `src/thread-tests.el` `thread-buffer-disposition-nil`: skip
- `src/thread-tests.el` `thread-buffer-disposition-silently`: crash 2
- `src/thread-tests.el` `thread-buffer-disposition-t`: skip
- `src/thread-tests.el` `thread-set-buffer-disposition`: crash 2
- `src/thread-tests.el` `thread-set-buffer-disposition-main-thread`: skip
- `src/thread-tests.el` `threads-all-threads`: crash 2
- `src/thread-tests.el` `threads-basic`: skip
- `src/thread-tests.el` `threads-condvar-mutex`: crash 2
- `src/thread-tests.el` `threads-condvar-name`: skip
- `src/thread-tests.el` `threads-condvar-name-2`: crash 2
- `src/thread-tests.el` `threads-condvar-type`: skip
- `src/thread-tests.el` `threads-condvar-wait`: crash 2
- `src/thread-tests.el` `threads-condvarp`: skip
- `src/thread-tests.el` `threads-condvarp-2`: crash 2
- `src/thread-tests.el` `threads-errors`: skip
- `src/thread-tests.el` `threads-io-switch`: crash 2
- `src/thread-tests.el` `threads-is-one`: skip
- `src/thread-tests.el` `threads-join`: crash 2
- `src/thread-tests.el` `threads-join-error`: skip
- `src/thread-tests.el` `threads-join-self`: crash 2
- `src/thread-tests.el` `threads-let-binding`: skip
- `src/thread-tests.el` `threads-live`: crash 2
- `src/thread-tests.el` `threads-main-thread`: skip
- `src/thread-tests.el` `threads-mutex-contention`: crash 2
- `src/thread-tests.el` `threads-mutex-lock-unlock`: skip
- `src/thread-tests.el` `threads-mutex-recursive`: crash 2
- `src/thread-tests.el` `threads-mutex-signal`: skip
- `src/thread-tests.el` `threads-mutex-type`: crash 2
- `src/thread-tests.el` `threads-mutexp`: skip
- `src/thread-tests.el` `threads-mutexp-2`: crash 2
- `src/thread-tests.el` `threads-name`: skip
- `src/thread-tests.el` `threads-signal-early`: crash 2
- `src/thread-tests.el` `threads-signal-main-thread`: skip
- `src/thread-tests.el` `threads-sticky-point`: crash 2
- `src/thread-tests.el` `threads-threadp`: skip
- `src/thread-tests.el` `threads-type`: crash 2
- `src/treesit-tests.el` `treesit-intersect-ranges`: crash 2
- `src/undo-tests.el` `undo-test0`: fail
- `src/undo-tests.el` `undo-test1`: fail
- `src/xdisp-tests.el` `xdisp-tests--find-directional-overrides-case-1`: crash 2
- `src/xfaces-tests.el` `xfaces-internal-color-values-from-color-spec`: fail
- `src/xfaces-tests.el` `xfaces-test-circular-inheritance`: crash 2
- `src/xml-tests.el` `libxml-tests`: fail
