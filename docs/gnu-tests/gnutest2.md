# GNU tests, part gnutest2: test/lisp/emacs-lisp

Made by `tools/ai/gnu-test-run.py`: GNU Emacs 31.1 test files, one process
per file, GNU `ert.el` on both sides.  Columns are tests, passed, failed,
skipped, expected failures, and crash or timeout.  "ok" is the number of
tests that pass on GNU batch here and also pass on the runtime.

**Tests passing on GNU: 1435.  Of these, passing on the runtime: 1382.**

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
| lisp/emacs-lisp/checkdoc-tests.el | 24 | 24 | 0 | 0 | 0 | - | 24 | 24 | 0 | 0 | 0 | - | 24/24 |
| lisp/emacs-lisp/cl-extra-tests.el | 38 | 38 | 0 | 0 | 0 | - | 38 | 38 | 0 | 0 | 0 | - | 38/38 |
| lisp/emacs-lisp/cl-generic-tests.el | 19 | 19 | 0 | 0 | 0 | - | 19 | 18 | 1 | 0 | 0 | - | 18/19 |
| lisp/emacs-lisp/cl-lib-tests.el | 27 | 26 | 0 | 0 | 1 | - | 27 | 26 | 0 | 0 | 1 | - | 26/26 |
| lisp/emacs-lisp/cl-macs-tests.el | 77 | 73 | 0 | 0 | 4 | - | 77 | 72 | 1 | 0 | 4 | - | 72/73 |
| lisp/emacs-lisp/cl-preloaded-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/cl-print-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 6 | 0 | 0 | 0 | - | 6/6 |
| lisp/emacs-lisp/cl-seq-tests.el | 60 | 60 | 0 | 0 | 0 | - | 60 | 60 | 0 | 0 | 0 | - | 60/60 |
| lisp/emacs-lisp/comp-cstr-tests.el | 93 | 93 | 0 | 0 | 0 | - | 93 | 93 | 0 | 0 | 0 | - | 93/93 |
| lisp/emacs-lisp/comp-tests.el | 3 | 0 | 0 | 3 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 0/0 |
| lisp/emacs-lisp/cond-star-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/copyright-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4/4 |
| lisp/emacs-lisp/derived-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 1 | 1 | 0 | 0 | - | 1/2 |
| lisp/emacs-lisp/easy-mmode-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4/4 |
| lisp/emacs-lisp/edebug-tests.el | 49 | 47 | 1 | 0 | 1 | - | 49 | 44 | 4 | 0 | 1 | - | 44/47 |
| lisp/emacs-lisp/eieio-tests/eieio-tests.el | 41 | 40 | 0 | 1 | 0 | - | 41 | 40 | 0 | 1 | 0 | - | 40/40 |
| lisp/emacs-lisp/ert-font-lock-tests.el | 40 | 35 | 0 | 1 | 4 | - | 40 | 35 | 0 | 1 | 4 | - | 35/35 |
| lisp/emacs-lisp/ert-tests.el | 72 | 72 | 0 | 0 | 0 | - | 72 | 70 | 2 | 0 | 0 | - | 70/72 |
| lisp/emacs-lisp/ert-x-tests.el | 19 | 19 | 0 | 0 | 0 | - | 19 | 17 | 2 | 0 | 0 | - | 17/19 |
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
| lisp/emacs-lisp/macroexp-tests.el | 6 | 6 | 0 | 0 | 0 | - | 6 | 4 | 2 | 0 | 0 | - | 4/6 |
| lisp/emacs-lisp/map-tests.el | 62 | 62 | 0 | 0 | 0 | - | 62 | 62 | 0 | 0 | 0 | - | 62/62 |
| lisp/emacs-lisp/map-ynp-tests.el | 2 | 2 | 0 | 0 | 0 | - | 2 | 0 | 2 | 0 | 0 | - | 0/2 |
| lisp/emacs-lisp/memory-report-tests.el | 3 | 3 | 0 | 0 | 0 | - | 3 | 3 | 0 | 0 | 0 | - | 3/3 |
| lisp/emacs-lisp/multisession-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 5 | 0 | 0 | 0 | - | 5/5 |
| lisp/emacs-lisp/nadvice-tests.el | 13 | 11 | 0 | 0 | 2 | - | 13 | 11 | 0 | 0 | 2 | - | 11/11 |
| lisp/emacs-lisp/oclosure-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 2 | 3 | 0 | 0 | - | 2/5 |
| lisp/emacs-lisp/package-tests.el | 40 | 40 | 0 | 0 | 0 | - | 40 | 38 | 2 | 0 | 0 | - | 38/40 |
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
| lisp/emacs-lisp/subr-x-tests.el | 46 | 46 | 0 | 0 | 0 | - | 46 | 46 | 0 | 0 | 0 | - | 46/46 |
| lisp/emacs-lisp/syntax-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 1 | 0 | 0 | 0 | - | 1/1 |
| lisp/emacs-lisp/tabulated-list-tests.el | 4 | 4 | 0 | 0 | 0 | - | 4 | 4 | 0 | 0 | 0 | - | 4/4 |
| lisp/emacs-lisp/testcover-tests.el | 30 | 30 | 0 | 0 | 0 | - | 30 | 28 | 2 | 0 | 0 | - | 28/30 |
| lisp/emacs-lisp/text-property-search-tests.el | 20 | 20 | 0 | 0 | 0 | - | 20 | 20 | 0 | 0 | 0 | - | 20/20 |
| lisp/emacs-lisp/thunk-tests.el | 9 | 9 | 0 | 0 | 0 | - | 9 | 9 | 0 | 0 | 0 | - | 9/9 |
| lisp/emacs-lisp/timer-tests.el | 6 | 5 | 0 | 1 | 0 | - | 6 | 5 | 0 | 1 | 0 | - | 5/5 |
| lisp/emacs-lisp/track-changes-tests.el | 1 | 1 | 0 | 0 | 0 | - | 1 | 0 | 1 | 0 | 0 | - | 0/1 |
| lisp/emacs-lisp/unsafep-tests.el | 5 | 5 | 0 | 0 | 0 | - | 5 | 4 | 1 | 0 | 0 | - | 4/5 |
| lisp/emacs-lisp/vtable-tests.el | 7 | 7 | 0 | 0 | 0 | - | 7 | 7 | 0 | 0 | 0 | - | 7/7 |
| lisp/emacs-lisp/warnings-tests.el | 4 | 3 | 0 | 0 | 1 | - | 4 | 3 | 0 | 0 | 1 | - | 3/3 |

## Remaining failures

Every test which passes on GNU and not here.  Causes marked "not traced further" were observed, not root-caused.
53 tests remain.


- **backtrace-tests.el** (9): A body with its own `while` runs on the compiled word VM, which pushes no special-form frames, so the `setq` frame the test expects is missing (known-defects `special-form-frames-missing-in-compiled-loop-bodies`; native). Tests: `backtrace-tests--backward-frame`, `backtrace-tests--expand-ellipses`, `backtrace-tests--expand-ellipsis`, `backtrace-tests--forward-frame`, `backtrace-tests--print-circle`, `backtrace-tests--print-gensym`, `backtrace-tests--single-and-multi-line`, `backtrace-tests--to-string`, `backtrace-tests--variables`.
- **bytecomp-tests.el** (1): The backtrace frame of a failing byte op names `funcall` of the compiled function instead of the op; compiled frames are native. Tests: `bytecomp--byte-op-error-backtrace`.
- **bytecomp-tests.el** (1): `byte-compile-file` signals no error: the reader does not fill `lread--unescaped-character-literals` (native reader). Tests: `bytecomp-tests--unescaped-char-literals`.
- **bytecomp-tests.el** (2): Negative zero: native float addition starts from 0, so `(+ -0.0)` and `(+ -0.0 0)` style forms give `0.0` where GNU keeps `-0.0`, and interpreted and compiled results then differ (native arithmetic). Tests: `bytecomp-tests-dynbind`, `bytecomp-tests-lexbind`.
- **bytecomp-tests.el** (1): `function-put` inside the compiled file is not seen by the later `macroexpand` at compile time: the value is `(nil)` for `(1 . 2)`; not traced further. Tests: `bytecomp-tests-function-put`.
- **cconv-tests.el** (1): The interpreted closure keeps the whole lexical environment instead of the free variables only (no `cconv-make-interpreted-closure` in the native capture). Tests: `cconv-safe-for-space`.
- **cconv-tests.el** (2): `(:documentation EXPR)` of `cl-defgeneric` is not evaluated into the docstring that `describe-function` prints. Tests: `cconv-tests-cl-defgeneric-:documentation`, `cconv-tests-cl-defgeneric-literal-:documentation`.
- **cconv-tests.el** (1): `(interactive (list d))` cannot see the closure variable `d`: the interactive form is not closed over (native closure capture). Tests: `cconv-tests-interactive-closure-bug51695`.
- **check-declare-tests.el** (1): `display-warning` is a stand-in which ignores `warning-prefix-function`, so file and line are not written (GNU warnings.el is not what runs). Tests: `check-declare-tests-warn`.
- **cl-generic-tests.el** (1): The byte compiler does not report the advertised-calling-convention error for a `cl-defmethod`; not traced further. Tests: `cl-generic-tests--advertised-calling-convention-bug58563`.
- **cl-macs-tests.el** (1): `macroexpand` of `cl-labels` returns another shape than GNU; the macro-expander entry is native and not traced further. Tests: `cl-macs--labels`.
- **derived-tests.el** (1): `:after-hook` runs before the delayed mode hooks: the `define-derived-mode` in force is the emacs-lib stand-in, not GNU derived.el. Tests: `derived-tests-after-hook-lexical`.
- **edebug-tests.el** (1): Edebug backtrace position differs (1403 for 1342): special-form frames of compiled loop bodies (see backtrace). Tests: `edebug-tests-backtrace-goto-source`.
- **edebug-tests.el** (1): The message capture holds nothing: the echo of `edebug-eval-expression` does not pass through `message`. Tests: `edebug-tests-evaluate-expressions`.
- **edebug-tests.el** (1): A `gv-define-expander` form instrumented by Edebug returns the value, not the form text; not traced further. Tests: `edebug-tests-gv-expander`.
- **ert-tests.el** (1): `ert--explain-equal` signals `wrong-type-argument stringp` for an uninterned or symbol comparison; not traced further. Tests: `ert-test-explain-equal`.
- **ert-tests.el** (1): The innermost recorded frame is `handler-bind-1`, not `signal`: a signal raised by a primitive pushes no frame (native). Tests: `ert-test-record-backtrace`.
- **ert-x-tests.el** (1): The ERT results buffer differs from GNU in the failure details (backtrace text). Tests: `ert-test-run-tests-interactively-2`.
- **ert-x-tests.el** (1): The minibuffer does not consult `minor-mode-map-alist`, so the bound `b` inserts itself. Tests: `ert-x-tests-simulate-keys`.
- **find-func-tests.el** (1): `find-function-library` of `dired` returns the path of the precompiled copy under build/ instead of `"dired"`. Tests: `find-func-tests--find-library-verbose`.
- **find-func-tests.el** (1): Minibuffer TAB completion of `o/or` does not complete the directory part. Tests: `find-func-tests--library-completion`.
- **gv-tests.el** (3): The `(setf NAME)` function of a `gv-define-expander` inside a byte-compiled file is void in the subprocess: compile-time `gv` setters are not kept by the compiler. Tests: `gv-define-expander-in-file`, `gv-define-expander-in-file-twice`, `gv-dont-define-expander-other-file`.
- **lisp-tests.el** (1): `forward-sexp` does not pair `"` given `$` (math delimiter) syntax (native `scan-lists`). Tests: `lisp-delete-pair-quotes-text-mode-syntax-table`.
- **macroexp-tests.el** (1): `eval-and-compile` under a dynamically bound `lexical-binding` returns nil at compile time for the second value; not traced further. Tests: `macroexp--dynbound-eval-and-compile`.
- **macroexp-tests.el** (1): The test starts `emacs` with options the runtime binary does not accept (exit status 2). Tests: `macroexp--tests-dynamic-variable-p`.
- **map-ynp-tests.el** (2): `map-y-or-n-p` with scripted keys quits: its `read-event` path does not take the unread events (input loop). Tests: `test-map-ynp-keys`, `test-map-ynp-kmacro`.
- **oclosure-tests.el** (3): Slot variables are not first in the closure environment (known-defects `interpreted-closure-env-order-oclosure-slots`; native). Tests: `oclosure-test`, `oclosure-test-mutate`, `oclosure-test-slot-value`.
- **package-tests.el** (1): `package--builtin-versions` comes from GNU's generated loaddefs.el (data file over 200 KB, not added). Tests: `package-test-builtin-package-info`.
- **package-tests.el** (1): loaddefs-gen writes `define-derived-mode` itself instead of an `autoload`: the stand-in macro has no `autoload-macro` declaration. Tests: `package-test-install-multifile`.
- **rmc-tests.el** (1): `read-char-from-minibuffer` gets no input from `unread-command-events` in batch. Tests: `test-read-multiple-choice`.
- **rmc-tests.el** (1): The help buffer `*Multiple Choice Help*` is not created: `read-multiple-choice` help path of the stand-in minibuffer. Tests: `test-read-multiple-choice-help`.
- **rx-tests.el** (2): `rx` with raw bytes: the set holds other characters than GNU (unibyte/multibyte raw byte ranges, native `regexp-opt-charset` data). Tests: `rx-char-any-raw-byte`, `rx-charset-or`.
- **shortdoc-tests.el** (1): An example of a `treesit` entry is not provided by the runtime (no tree-sitter). Tests: `shortdoc-examples`.
- **testcover-tests.el** (1): Testcover instrumentation calls the `dolist` macro as a function: `invalid-function dolist`. Tests: `testcover-tests-dotimes-dolist`.
- **testcover-tests.el** (1): A macro with a vector debug spec is instrumented so that its variable is void (`val`). Tests: `testcover-tests-vector-in-macro-spec-bug-25316`.
- **track-changes-tests.el** (1): The random edit sequence diverges; the change-hook positions of one editing primitive differ, not isolated. Tests: `track-changes-tests--random`.
- **unsafep-tests.el** (1): `unsafep` returns nil for a function which GNU marks unsafe (`delete-file` through `not`): a `safe-function` property differs. Tests: `test-unsafep/unsafe`.
