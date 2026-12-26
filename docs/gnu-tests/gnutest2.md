# GNU tests, part gnutest2: test/lisp/emacs-lisp

Made by `tools/ai/gnu-test-run-single.py`: GNU Emacs 31.1 test files, one process
per file, GNU `ert.el` on both sides.  Columns are tests, passed, failed,
skipped, expected failures, and crash or timeout.  "ok" is the number of
tests that pass on GNU batch here and also pass on the runtime.

**Tests passing on GNU: 1435.  Of these, passing on the runtime: 1317.**

Before this work: 1178 of the same tests passed (the prebuilt runtime of
lane/cloud-base-r188b).

| file | GNU tests | pass | fail | skip | xfail | crash/timeout | NeLisp tests | pass | fail | skip | xfail | crash/timeout | ok |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| lisp/emacs-lisp/backquote-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2/2 |
| lisp/emacs-lisp/backtrace-tests.el | 9 | 9 | 0 | 0 | 0 | - | 9 | 0 | 9 | 0 | 0 | - | 0/9 |
| lisp/emacs-lisp/benchmark-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/bindat-tests.el | 29 | 29 | 0 | 0 | 0 | - | 29 | 29 | 0 | 0 | 0 | - | 29/29 |
| lisp/emacs-lisp/byte-run-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2/2 |
| lisp/emacs-lisp/bytecomp-tests.el | 106 | 104 | 1 | 1 | 0 | - | 106 | 99 | 6 | 1 | 0 | - | 99/104 |
| lisp/emacs-lisp/cconv-tests.el | 18 | 18 | 0 | 0 | 0 | - | 18 | 14 | 4 | 0 | 0 | - | 14/18 |
| lisp/emacs-lisp/check-declare-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 5 | 1 | 0 | 0 | - | 5/6 |
| lisp/emacs-lisp/checkdoc-tests.el | 24 | 24 | 0 | 0 | 0 | - | 24 | 18 | 6 | 0 | 0 | - | 18/24 |
| lisp/emacs-lisp/cl-extra-tests.el | 38 | 38 | 0 | 0 | 0 | - | 38 | 38 | 0 | 0 | 0 | - | 38/38 |
| lisp/emacs-lisp/cl-generic-tests.el | 19 | 19 | 0 | 0 | 0 | - | 19 | 18 | 1 | 0 | 0 | - | 18/19 |
| lisp/emacs-lisp/cl-lib-tests.el | 27 | 26 | 0 | 0 | 1 | - | 27 | 26 | 0 | 0 | 1 | - | 26/26 |
| lisp/emacs-lisp/cl-macs-tests.el | 77 | 73 | 0 | 0 | 4 | - | 77 | 72 | 1 | 0 | 4 | - | 72/73 |
| lisp/emacs-lisp/cl-preloaded-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/cl-print-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 5 | 1 | 0 | 0 | - | 5/6 |
| lisp/emacs-lisp/cl-seq-tests.el | 60 | 60 | 0 | 0 | 0 | - | 60 | 60 | 0 | 0 | 0 | - | 60/60 |
| lisp/emacs-lisp/comp-cstr-tests.el | 93 | 93 | 0 | 0 | 0 | - | 93 | 93 | 0 | 0 | 0 | - | 93/93 |
| lisp/emacs-lisp/comp-tests.el | 3 | 0 | 0 | 3 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 0/0 |
| lisp/emacs-lisp/cond-star-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/copyright-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4/4 |
| lisp/emacs-lisp/derived-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 1 | 1 | 0 | 0 | - | 1/2 |
| lisp/emacs-lisp/easy-mmode-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4/4 |
| lisp/emacs-lisp/edebug-tests.el | 49 | 47 | 1 | 0 | 1 | - | 49 | 43 | 5 | 0 | 1 | - | 43/47 |
| lisp/emacs-lisp/eieio-tests/eieio-tests.el | 41 | 40 | 0 | 1 | 0 | - | 0 | 0 | 0 | 0 | 0 | load error | 0/40 |
| lisp/emacs-lisp/ert-font-lock-tests.el | 40 | 35 | 0 | 1 | 4 | - | 40 | 35 | 0 | 1 | 4 | - | 35/35 |
| lisp/emacs-lisp/ert-tests.el | 72 | 72 | 0 | 0 | 0 | - | 72 | 69 | 3 | 0 | 0 | - | 69/72 |
| lisp/emacs-lisp/ert-x-tests.el | 19 | 19 | 0 | 0 | 0 | - | 19 | 15 | 4 | 0 | 0 | - | 15/19 |
| lisp/emacs-lisp/find-func-tests.el | 6 | 5 | 1 | 0 | 0 | - | 6 | 3 | 3 | 0 | 0 | - | 3/5 |
| lisp/emacs-lisp/float-sup-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/generator-tests.el | 92 | 92 | 0 | 0 | 0 | - | 92 | 92 | 0 | 0 | 0 | - | 92/92 |
| lisp/emacs-lisp/gv-tests.el | 10 | 8 | 0 | 0 | 2 | - | 10 | 5 | 3 | 0 | 2 | - | 5/8 |
| lisp/emacs-lisp/hierarchy-tests.el | 68 | 68 | 0 | 0 | 0 | - | 68 | 68 | 0 | 0 | 0 | - | 68/68 |
| lisp/emacs-lisp/icons-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2/2 |
| lisp/emacs-lisp/let-alist-tests.el | 8 | 8 | 0 | 0 | 0 | - | 8 | 8 | 0 | 0 | 0 | - | 8/8 |
| lisp/emacs-lisp/lisp-mnt-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 6 | 0 | 0 | 0 | - | 6/6 |
| lisp/emacs-lisp/lisp-mode-tests.el | 23 | 23 | 0 | 0 | 0 | - | 23 | 23 | 0 | 0 | 0 | - | 23/23 |
| lisp/emacs-lisp/lisp-tests.el | 36 | 36 | 0 | 0 | 0 | - | 36 | 35 | 1 | 0 | 0 | - | 35/36 |
| lisp/emacs-lisp/macroexp-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 3 | 3 | 0 | 0 | - | 3/6 |
| lisp/emacs-lisp/map-tests.el | 62 | 62 | 0 | 0 | 0 | - | 62 | 62 | 0 | 0 | 0 | - | 62/62 |
| lisp/emacs-lisp/map-ynp-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 0 | 2 | 0 | 0 | - | 0/2 |
| lisp/emacs-lisp/memory-report-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 3/3 |
| lisp/emacs-lisp/multisession-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5/5 |
| lisp/emacs-lisp/nadvice-tests.el | 13 | 11 | 0 | 0 | 2 | - | 13 | 11 | 0 | 0 | 2 | - | 11/11 |
| lisp/emacs-lisp/oclosure-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 2 | 3 | 0 | 0 | - | 2/5 |
| lisp/emacs-lisp/package-tests.el | 40 | 40 | 0 | 0 | 0 | - | 35 | 29 | 6 | 0 | 0 | load error | 29/40 |
| lisp/emacs-lisp/package-vc-tests.el | 45 | 41 | 0 | 4 | 0 | - | 45 | 41 | 0 | 4 | 0 | - | 41/41 |
| lisp/emacs-lisp/pcase-tests.el | 14 | 14 | 0 | 0 | 0 | - | 14 | 14 | 0 | 0 | 0 | - | 14/14 |
| lisp/emacs-lisp/pp-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5/5 |
| lisp/emacs-lisp/range-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/regexp-opt-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 2 | 0 | 0 | 0 | - | 2/2 |
| lisp/emacs-lisp/ring-tests.el | 24 | 24 | 0 | 0 | 0 | - | 24 | 24 | 0 | 0 | 0 | - | 24/24 |
| lisp/emacs-lisp/rmc-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 3 | 2 | 0 | 0 | - | 3/5 |
| lisp/emacs-lisp/rx-tests.el | 36 | 36 | 0 | 0 | 0 | - | 36 | 34 | 2 | 0 | 0 | - | 34/36 |
| lisp/emacs-lisp/seq-tests.el | 52 | 52 | 0 | 0 | 0 | - | 52 | 52 | 0 | 0 | 0 | - | 52/52 |
| lisp/emacs-lisp/shadow-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/shortdoc-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 4 | 1 | 0 | 0 | - | 4/5 |
| lisp/emacs-lisp/subr-x-tests.el | 46 | 46 | 0 | 0 | 0 | - | 46 | 44 | 2 | 0 | 0 | - | 44/46 |
| lisp/emacs-lisp/syntax-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/tabulated-list-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4/4 |
| lisp/emacs-lisp/testcover-tests.el | 30 | 30 | 0 | 0 | 0 | - | 30 | 27 | 3 | 0 | 0 | - | 27/30 |
| lisp/emacs-lisp/text-property-search-tests.el | 20 | 20 | 0 | 0 | 0 | - | 20 | 20 | 0 | 0 | 0 | - | 20/20 |
| lisp/emacs-lisp/thunk-tests.el | 9 | 9 | 0 | 0 | 0 | - | 9 | 9 | 0 | 0 | 0 | - | 9/9 |
| lisp/emacs-lisp/timer-tests.el | 6 | 5 | 0 | 1 | 0 | - | 6 | 5 | 0 | 1 | 0 | - | 5/5 |
| lisp/emacs-lisp/track-changes-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 0 | 1 | 0 | 0 | - | 0/1 |
| lisp/emacs-lisp/unsafep-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 3 | 2 | 0 | 0 | - | 3/5 |
| lisp/emacs-lisp/vtable-tests.el | 7 | 7 | 0 | 0 | 0 | - | 7 | 7 | 0 | 0 | 0 | - | 7/7 |
| lisp/emacs-lisp/warnings-tests.el | 4 | 3 | 0 | 0 | 1 | - | 4 | 3 | 0 | 0 | 1 | - | 3/3 |
