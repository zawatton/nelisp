# Known GNU compatibility defects

### GNU-CL-HEAD-FIELDS

`cl-defmethod` will dispatch `(head VALUE ...)` on `VALUE` and accept the trailing fields during expansion. [GNU Emacs 31.1 cl-generic.el:1405–1415](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/lisp/emacs-lisp/cl-generic.el#L1405-L1415)

### GNU-CL-METHOD-QUALIFIERS

`cl-defmethod` will retain custom qualifiers at expansion and let `cl-generic-combine-methods` determine their meaning. [GNU Emacs 31.1 cl-generic.el:567–574,595–598](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/lisp/emacs-lisp/cl-generic.el#L567-L598)

### bare-reader-buffer-forms

Buffer forms of the substrate corpus that the bare reader (no editor library) answers differently. `eval-elisp-source` without its artifact cache lacks the prelude's buffer functions. In bare `target/nelisp`, `insert` runs no change hooks, `text-properties-at` checks neither the narrowing nor a dead buffer, and `combine-after-change-execute` is missing. The editor runtime (`bin/nemacs --batch`) gives GNU's answer for forms 81, 84 and 85 (checked 2026-12-24).

### regexp-size-limit

The native regexp compiler has its own size limits. Some patterns for which GNU Emacs signals `(invalid-regexp "Regular expression too big")`, such as an alternation of 8,000 short words, compile and match in NeLisp. Patterns beyond the limits of NeLisp signal the same error. [GNU Emacs 31.1 regex-emacs.c](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/regex-emacs.c)

### regexp-plain-unibyte-wide-case

Under a case table that maps an ASCII character to a character past 255, GNU Emacs truncates the translated pattern of a plain regexp (one without special characters) when it searches a unibyte buffer, so `x` is never found there. NeLisp finds it. With an image between 128 and 255 GNU's backward search of `x+` in a unibyte buffer misses a match that NeLisp finds. After a failing search with a count above 1, GNU keeps the old match data for plain patterns with a non-ASCII image; NeLisp keeps those of the last match found.

### regexp-class-pattern-cache

GNU Emacs reuses a compiled pattern without folding when only the case table has changed, so `[[:upper:]]` directly after `set-case-table`, or in a buffer with another case table, may answer for the previous table until the pattern leaves the cache of 20 patterns. NeLisp compiles such a pattern again and answers for the table in force. The tests flush GNU's cache first.

### regexp-simple-search-count

A search for plain text with a COUNT above 1 that fails after some matches leaves the match data of the last match. GNU Emacs does the same with its fast search, but its simple search, which it uses under a case table that maps an ASCII letter of the text to a non-ASCII character, leaves the match data alone.

### case-table-changed-in-place

After `set-case-syntax-pair` on the case table of a buffer, folding searches in that buffer use the new pairs at once. GNU Emacs computes the canonical table in `set-case-table` and searches with the old one until then.

### regexp-wide-image-fastmap

Under a case table whose image of an ASCII character is wide, GNU Emacs reads outside its 256-byte first-character map in a backward search of unibyte text, so the answer depends on unrelated memory; and a backward search for a literal whose image is Latin-1 refuses the literal itself. NeLisp finds the match. The same holds for `\=` as the first element.

### regexp-nonascii-class-wide-image

In unibyte text under such a table, GNU Emacs asks `[:nonascii:]` and `[:multibyte:]` about the wide image of an ASCII character, so `looking-at` accepts it while a search does not start there. NeLisp asks about the character itself.

### regexp-category-pattern-cache

GNU Emacs keeps a compiled pattern whose first-character map was made with the previous category table, so a search with `\cX` directly after `modify-category-entry` may still answer for the old table until the pattern leaves the cache of 20 patterns. NeLisp reads the category table at every search and answers for the current one. `test/par-rx-route-zero.el` empties the cache of GNU before such comparisons. [GNU Emacs 31.1 search.c, compile_pattern](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/search.c)

### read-no-break-space

GNU's reader treats U+00A0 as white space. The native reader of NeLisp reads it as part of a symbol: `(car (read-from-string "x\u00a0y"))` is `x` in GNU and a three-character symbol in NeLisp. The reader in Lisp, used for the forms the native one declines, skips it.

### eq-floats-and-bignums

GNU allocates each float and bignum, so two equal ones need not be `eq`. NeLisp compares them by value: `(let ((h (make-hash-table :test 'eq))) (puthash 1.0 t h) (gethash 1.0 h))` is nil in GNU for two separately read constants and t in NeLisp.

### bignum-float-rounding

GNU divides exactly in `floor`, `ceiling`, `round` and `truncate` with two arguments. NeLisp divides as floats when the divisor is one: `(floor 100000000000000000001 0.5)` is `200000000000000000002` in GNU and `200000000000000000000` in NeLisp.

### secure-hash-sha3

GNU computes `sha3-224` to `sha3-512` itself and lists them in `(secure-hash-algorithms)`. NeLisp runs the `openssl` program for them and lists only the MD5, SHA-1 and SHA-2 names.

### wrong-arity-data-of-a-subr-called-by-funcall

`(condition-case e (funcall #'format) (error e))` is `(wrong-number-of-arguments format 0)` in GNU. NeLisp gives the subr object, `#<subr format>`, in place of the name.

### make-byte-code-accepts-bad-arguments

`(make-byte-code "zz" "a" [1 2] 1)` signals `Invalid byte-code object` in GNU. NeLisp returns an object.

### watcher-where-after-let-of-automatic-local

Unwinding a `let` of the default value of a watched, automatically buffer-local variable passes the current buffer as WHERE. GNU passes nil.

### native-compile-dynamic-lambda

`(native-compile (list 'lambda nil body))` under dynamic binding signals `native-ice` "Dynamic LIMPLE function is unsupported". GNU compiles it.

### print-char-table

GNU prints a char-table as `#^[...]`. NeLisp prints one made by `make-char-table` as a short vector: `(format "%s" (make-char-table 'x))`.
### insert-bad-character

The native `insert` accepts an integer past the last character: `(insert 4194304)` inserts a raw byte where GNU Emacs signals `(wrong-type-argument char-or-string-p 4194304)`, and `(insert -1)` signals `characterp` instead of `char-or-string-p`. With change hooks set, the wrapper signals GNU's error.

### insert-read-only-between-arguments

`(insert (propertize "ab" 'read-only t) "cd")` returns normally. GNU Emacs checks before each argument and signals `text-read-only` for `"cd"`; NeLisp checks once before the first.

### labeled-restriction-widen

In `(with-restriction 2 4 :label 'x (widen) (list (point-min) (point-max)))`, NeLisp's `widen` removes the labeled restriction and answers `(1 7)` for a buffer of six characters; GNU Emacs answers `(2 4)`.
### debugger-not-called-on-errors

`(let ((debug-on-error t) (debugger (lambda (&rest a) (push a log)))) (condition-case-unless-debug nil (car 1) (error nil)))` calls `debugger` with `(error DATA)` in GNU Emacs; NeLisp never calls it from the evaluator (only the native-code handler port does, `lisp/nelisp-eln-handler-port.el`). GNU calls it where the error is signalled, with the bindings of that place, so the native `signal` path has to look for the handler clause before it unwinds; matching the clause after unwinding would run the debugger with the wrong bindings.

### debug-on-next-call

`(progn (setq debug-on-next-call t) (f 1))` calls `debugger` with `(t)` before entering `f`, and with `(exit VALUE)` after it, in GNU Emacs; NeLisp ignores the variable. The evaluator would have to read it on every call (the native call path has a debug-policy word at env+112, but nothing sets it from this variable).

### evaluator-depth-count

`max-lisp-eval-depth` counts differently: with the default 1600, `(defun rec (n) (if (= n 0) 0 (1+ (rec (1- n)))))` signals `excessive-lisp-nesting` at `(rec 700)` in GNU Emacs and returns in NeLisp, and `(eval f t)` of 1700 nested `progn` forms signals only in GNU Emacs. `(copy-tree x)` of a list nested 5000 deep signals in GNU Emacs and copies in NeLisp.


### insert-file-contents-cut-character

`insert-file-contents` of a byte range that cuts a multibyte character detects a coding system for the fragment in GNU Emacs; NeLisp decodes it as UTF-8.

### forward-word-unibyte-high-byte

In a unibyte buffer `forward-word` treats a byte above 127 as the Latin-1 character with that code, so `"ab\351cd"` is one word; GNU Emacs treats it as a raw byte, which is no word constituent, and stops at position 3. r187 gives the same answer.

### libxml-parsing-missing

`(libxml-parse-html-region (point-min) (point-max))` and `libxml-parse-xml-region` are not defined: the runtime links no libxml2. Tests of eww that render HTML are skipped.


### public-suffix-list-missing

`(url-domsuf-cookie-allowed-p "fsf.org")` reads `publicsuffix.txt.gz` from `data-directory`, which `vendor/emacs-etc` does not carry; NeLisp signals `(wrong-type-argument stringp nil)` unless the system has its own list.

### regexp-word-end-under-child-syntax-table

In an `emacs-lisp-mode` buffer holding `R A.`, under `(make-syntax-table emacs-lisp-mode-syntax-table)`, searching for `\>`, then `A\>`, then `\>` from the start gives `(2 4 2)` in GNU Emacs and `(2 nil nil)` in NeLisp: the native matcher stops seeing word ends until `nlre-clear-syntax-cache` runs. The maps in `nlre--nat-caps` are unchanged by the failing search, so the stale state is inside the native matcher or its pattern cache (`lisp/nelisp-stdlib-regexp.el`, `lisp/nelisp-cc-jit-regex.el`). `checkdoc` hits this, asking to add an argument that the docstring already names (6 GNU tests of `checkdoc-tests.el`).

### eieio-compat-not-vendored

`(require 'eieio)` in a test signals `file-missing` for `eieio-compat`, and `(require 'package-x)` likewise: neither GNU file is under `vendor/emacs-lisp`. This loses all 40 tests of `eieio-tests.el` and the tests of `package-tests.el` that need `package-x`. It needs the two files vendored, not a native redesign.

### interpreted-closure-env-order-oclosure-slots

`(let ((i 44)) (oct--fst (oclosure-lambda (oct (fst 1) (snd 2)) () (list fst i snd))))`
answers 1 on GNU and 44 here. `oclosure--get` indexes the closure's
environment, and GNU (through `cconv-make-interpreted-closure`) puts the slot
variables named by the body's leading `(if t nil SLOT...)` first; the native
capture does not order them. Seen in oclosure-tests.el (3 tests). The fix
belongs in the native closure capture (lisp/nelisp-cc-sf-lambda.el).
### char-table-is-a-vector

`(vectorp (make-char-table 'x))` is t; GNU Emacs answers nil. A char-table needs an object type of its own.

### subr-is-a-cons

A primitive function is stored as a cons: `(consp (symbol-function 'car))` is t and its `car` is the symbol `builtin`, where GNU Emacs has an opaque subr object. GNU code that asks `(consp def)` before `subrp` takes the wrong branch; `describe-function` calls `car` "a builtin" instead of "a primitive-function".
### ascii-strings-are-unibyte

`(multibyte-string-p (with-temp-buffer (insert "a") (buffer-string)))` is t in GNU and nil here, as is `(multibyte-string-p (string-to-multibyte "a"))`: a string has no flag of its own. So `(concat (buffer-string) (unibyte-string 195))` gives the character 195 where GNU gives the raw byte 4194243.

### iso-2022-partial

`(decode-coding-string "\e-Ai" 'iso-2022-7bit)` signals `coding-system-error` here: only the ASCII, JIS X 0201 Roman and JIS X 0208 designations are decoded, and only ASCII is encoded. The other ISO 2022 charsets and variants are not coded.

### invocation-name-not-emacs

`(call-process (concat invocation-directory invocation-name) nil t nil "-Q" "-batch" "-l" "erc" "-eval" "(princ 1)")` prints the usage line of the bare binary: it neither restores the runtime dump nor takes these options. `bin/nemacs` does, but is not what `invocation-name` names.

### srecode-templates-missing

`(srecode-load-tables-for-mode 'srecode-template-mode)` finds nothing: `vendor/emacs-etc` has no `srecode/` directory.

### bytecomp-preloaded-compiler-macros

`(byte-compile '(lambda () (backward-char)))` differs from a GNU Emacs that has only loaded what `-Q -batch` loads: `bytecomp` is preloaded here, so `backward-char` already carries its compiler macro (`byte-opt.el`) and interpreted code expands it, where GNU has none until `bytecomp` is loaded. `test/par-json-motion.el` fails through it.

### handler-bind-runs-after-unwinding

`(catch 'x (handler-bind ((error (lambda (_) (throw 'x (boundp 'v))))) (let ((v 1)) (defvar v) (signal 'error nil))))` is t in GNU and nil here: `handler-bind-1` runs the handler after the stack between the signal and the handler frame is unwound, GNU runs it inside the signal. `test/par-langs2-tools.el` fails through it.

### raw-closure-environment-special-names

The environment a closure captures, read raw, holds names of special variables which GNU does not show: `((a . 1) nv-s1 nv-ns1)` for `((a . 1))` (`test/par-nested-env2`, rows KD; `test/par-startup`, the "env raw" rows). `test/par-nested-env`, row "big call twice", gives `(t t nil)` for `(t t t)`; its cause is not known. All three rows differ since r187 at the latest.
### regexp-caret-after-repetition

`^` in the middle of a regexp, not at its start or at the start of a group or branch, is a literal in GNU Emacs; NeLisp still reads it as a line anchor. `(string-match ".*?^b" "a^b")` is 0 in GNU Emacs and nil in NeLisp.

### native-reader-drops-string-properties

`load` keeps the properties of `#("..." ...)` literals by reading such files
with the Lisp reader; the native reader (used for `.elc` constants and
`nelisp--read-all-from-string-native`) drops them:

    (text-properties-at 0 (car (nelisp--read-all-from-string-native
                                "#(\"a\" 0 1 (face bold))")))   ; => nil

Keeping them natively needs GC-rooted reader state passed to the Lisp
property table.  Load time does not depend on it (erc-tests.el: 0.32-0.41 s
through the Lisp reader, 0.37-0.42 s through the native one, GNU 0.10-0.17 s).

### special-form-frames-missing-in-compiled-loop-bodies

With `(defun f () (setq r (backtrace-get-frames)) (while nil))`, interpreted on
both, GNU Emacs keeps the `setq` frame between `backtrace-get-frames` and `f`;
NeLisp has none. A body with a `while` form of its own is compiled to the word
VM (`nelisp--fx-table`, `nl_apply_lambda_inner`), and the compiled tier pushes no
special-form frames. Seen in backtrace-tests.el (the frame after
`backtrace-tests--setup-buffer` in 8 tests). It needs frames from the compiled
tier, or that tier off while the frames are observable.
Measurements and designs: docs/design/backtrace-frames-compiled-tier.md.

### eager-expansion-load-time

Loading a source file expands each top-level form first, as GNU does. Measured
(local, `load` of the source): gnus.el 0.11 s without the full expansion, 0.22 s
with it; org.el 6.44 s without, 6.55-6.60 s with. The difference is the time in
`internal-macroexpand-for-load` itself (about 0.13 s for gnus.el, about 6 us per
form node); `macroexp` is byte-compiled. Recovering it needs `macroexp` in
native code, which the general compiler would have to do. Not fixed.

cloud/gnutest4 profiled the same walk (124ff3d1): `bytecomp.el` from source
costs 1209 M instructions with eager expansion and 1111 M without (+8.8 %), and
running `macroexp.el` through the word VM instead costs 1750 M, so the byte
code in use is the faster of the two.

### get-ignores-overriding-plist-environment

`(let ((overriding-plist-environment '((a b 1)))) (get 'a 'b))` is 1 on GNU and
nil here (also through `function-get`), so a top-level `function-put` does not
reach macro expansion during `byte-compile-file`. `get` is native; the fix
adds a variable lookup to a hot path and needs numbers first.

### eval-does-not-bind-macroexp-dynvars

`(eval '(progn (defvar v) (eval-and-compile (defun f () (bound-and-true-p v))
(defun g (x) (let ((v x)) (f)))) (g 7)) t)` is 7 on GNU and nil here. GNU
eval_sub binds `macroexp--dynvars` to the local declarations while it expands a
macro; `nl_cons_macro_apply_eval_w` binds only `lexical-binding`.

### stray-declare-is-silent

GNU's `declare` (subr.el) warns "Stray `declare' form" when it is evaluated or
compiled. Here two no-op stand-ins define it (emacs-eval.el and
emacs-network-syscall-shim.el, the latter without an `fboundp` guard). GNU's
macro needs `macroexp` when boot code runs a `declare` in a plain body.

### builtin-headed-list-prints-as-subr

`(prin1-to-string '(builtin a . b))` is `"(builtin a . b)"` in GNU Emacs and `"#<subr a>"` in NeLisp (`par-builtin-list`).

### coding-system-detection

Decoding with `tibetan-iso-8bit`, or detecting with `undecided`, `nil` and `prefer-utf-8`, gives other text than GNU Emacs for some byte strings (`par-intl2-file`).

### r192-manual-rows

The tests added with r192 for hand-checked functions still differ from GNU Emacs 31.1 in places where r191 differs too. Causes: the arity data of `wrong-number-of-arguments` lacks `many` or GNU's form; a function prints as a closure where GNU prints a subr, or the reverse; a malformed `cond` clause; `default-toplevel-value` inside `let`; `fixnump`; the printed form of `make-keymap` results and of obarrays. Rows: `par-cxman1-lists`, `par-cxman1-numbers`, `par-cxman1-sequences`, `par-cxman1-strings`, `par-cxman1-symbols`, `par-cxman2-compile-defun`, `par-cxman2-compile-time-macros`, `par-cxman2-cond-malformed`, `par-cxman2-control-forms`, `par-cxman2-default-toplevel-value`, `par-cxman2-manual-functions`, `par-cxman2-manual-variables`, `par-cxman2-obsolete-functions`, `par-cxman3-backward-prefix-chars`, `par-cxman3-basic-positions`, `par-cxman3-buffer-string`, `par-cxman3-column`, `par-cxman3-line-motion`, `par-cxman4-abbrevs`, `par-cxman4-call-process`, `par-cxman4-keymaps`, `par-cxman4-process-execution`, `par-cxman4-process-lines-ignore`, `par-cxman4-process-shell-command`, `par-cxman4-process-state`. Planned for r193.

### r192-2-recorded-rows

Six rows came with r192-2 which record a difference. r192 differs from GNU Emacs 31.1 in the same places in five of them; `par-cxsym1-mode-line-map` stops in its helper file on r192, so it could not be compared. `par-cxelisp2-reader-symbol-escape-eof` and 244 of the 20751 rows of `par-cxelisp2-corpus` (787 with r192): a symbol which ends in a lone backslash at the end of the text, as in `(read-from-string "foo\\")`, signals `end-of-file` in GNU and is read as a symbol here. `par-cxelisp1-dotted-call`: for a call with a dotted argument list GNU signals `invalid-function`, NeLisp `void-function`. `par-cxpkg2-float-eq`: two NaN constants are `eq` here and not in GNU. `par-cxsym1-mode-line-map`: GNU prints a doc string with two line breaks inside a byte-code object. `par-cxcmd2-bovine-grammar-mode`: `semantic/bovine/grammar` is not among the vendored libraries.

### help-first-release-news-index

`help-fns--first-release` reads the `NEWS.*` files in `data-directory` for the line "Probably introduced at or before Emacs version N" in `describe-function` and `describe-variable`. `vendor/emacs-etc` has no NEWS files, so NeLisp leaves that line out where GNU Emacs 31.1 prints it (rows `par-cxhelp1-back`, `par-cxhelp1-key`, `par-cxhelp1-symbol` and `par-describe-variable-help` where they show it). The one exception is a fixed answer for `fill-column` (`emacs-help--first-release`). The repair is to ship the NEWS files with the runtime data.

### text-change-deactivate-mark

GNU Emacs 31.1 sets `deactivate-mark` on every buffer modification (`prepare_to_modify_buffer` in insdel.c). NeLisp's editing primitives do not, so it stays nil after `insert`, `delete-region` or `put-text-property` (row `par-cxkeys1-textedit`, lines `insert-local=`). Setting it from `before-change-functions` was tried and dropped: a non-nil global hook switches off the unhooked fast paths and made insert/delete about six times slower. The repair belongs in the change protocol of `emacs-buffer-builtins.el`.

### mode-buffer-local-fontifier-variables

The font-lock region shortcut (`emacs-font-lock-builtins.el`) makes `font-lock-fontify-syntactically-function` and `font-lock-fontify-region-function` buffer-local in modes where GNU Emacs 31.1 keeps them global, so `buffer-local-variables` lists them (row `par-cxkeys1-modes`). Keeping them global meant switching the shortcut off, which was rejected. The same row also misses `deactivate-mark` in buffers edited during mode setup (see `text-change-deactivate-mark`).

### r193-recorded-rows

Rows that came with r193 and still differ from GNU Emacs 31.1. They compare whole help buffers, keymaps and mode set-ups: `par-cxhelp1-apropos`, `par-cxhelp1-back`, `par-cxhelp1-bindings`, `par-cxhelp1-key`, `par-cxhelp1-menu` (107 menu items, GNU 108), `par-cxhelp1-mode`, `par-cxhelp1-source`, `par-cxhelp1-source-map`, `par-cxhelp1-symbol`, `par-cxkeys1-maps`, `par-cxkeys1-modes`, `par-cxkeys1-textedit`. Known causes: the help text names GNU's natively compiled functions as such, `text-change-deactivate-mark` and `mode-buffer-local-fontifier-variables` above, and properties of single menu entries. The remaining lines are not analysed.

### no-threads

`(featurep 'threads)` is nil, although `make-thread` and `thread-join` run. GNU's `thread-tests.el` skips 36 tests that GNU runs.



### process-pty

A subprocess is always connected by pipes. `(process-tty-name (make-process :name "p" :command '("sleep" "1") :connection-type 'pty))` is a terminal name in GNU Emacs and nil in NeLisp (`make-process/connection-type/*` and `make-process/noquery-stderr` in `process-tests.el`). A pty needs the spawn code to open `/dev/ptmx`, make the child a session leader and give it the slave as its controlling terminal.

### libxml-parse

`(with-temp-buffer (insert "<a>x</a>") (libxml-parse-xml-region (point-min) (point-max)))` is `(a nil "x")` in GNU Emacs and nil in NeLisp: there is no XML or HTML parser.

### sqlite-object-type

`(type-of (sqlite-open))` is `sqlite` in GNU Emacs and `vector` in NeLisp. The database and statement objects need their own object types.

### default-value-under-dynamic-binding

With `(defvar v 1)`, `(let ((v 2)) (setq-default v 3) (default-toplevel-value 'v))` is 1 in GNU Emacs and 3 in NeLisp after `setq-default` inside nested bindings (`binding-test-toplevel-values`).

### defvar-bool

GNU converts a value stored in a boolean C variable to t or nil: `(let ((display-hourglass 5)) display-hourglass)` is t there and 5 in NeLisp. The variables have no forwarding.

### error-object-identity

An error caught and signaled again with `(signal (car err) (cdr err))`, or passed through `condition-case` in two places, is the same object in GNU Emacs; NeLisp builds a new list, so `eq` answers nil (`eval-tests--error-id`).

### uncaught-error-backtrace

In batch mode GNU Emacs prints `Error: error ("Boo")` and one ` foo()` line per frame for an uncaught error. NeLisp prints `nelisp: uncaught error: ...` with its own frame format (`eval-tests/backtrace-in-batch-mode`).



### length-of-char-table-in-compiled-code

A table made by `make-char-table` can be an eight-slot vector inside. `(funcall (byte-compile (lambda () (length (make-char-table nil)))))` is 4194304 in GNU Emacs and 8 in NeLisp (`fns-tests-length`). Declining that case in the VM's `length` leaf breaks the runtime bake: internal code reads the eight slots through `length`. It needs a char-table object type of its own, or those readers changed first.


## r193-2-left-out

### tty-face-colors

On a terminal with more than 8 colors, GNU loads `term/xterm`, registers its
colors and recalculates the faces for a color display. NeLisp keeps the faces
of the image. Doing it at each start cost 0.40 s (load 0.04 s, face passes the
rest). The `test/disp1-screen/faces-*.el` comparisons that need these colors
are expected to differ. A repair has to do this at the bake, or make the face
passes much cheaper.

### ascii-symbol-name-multibyteness

A symbol with an ASCII name read from a source file that also holds non-ASCII
text answers t to `multibyte-string-p` of its name; GNU answers nil.

## r193-2-recorded-rows

### par-circular-walks

The error for a circular list carries a cons of the cycle. GNU Emacs and NeLisp
name another cons of the same cycle in three lines of `test/par-circular-walks`;
nothing else differs.

## menu-key-uninterned-symbols

A key vector with an uninterned symbol: GNU Emacs replaces it by the interned
symbol of the same name in `define-key` and `lookup-key` (`reorder_modifiers`
interns the name). NeLisp keeps the uninterned symbol, so a binding made with
one is not found under the interned name. Older than r193.

### windows-network

Windows x86-64 answers differently from the Linux goldens in these rows of
`tools/net-wine-rows.sh` (GNU Emacs on Windows was not run, so what it says
there is not measured).

- AF_UNIX (`:family local`) and seqpacket sockets do not exist, so the `unix`,
  `unix-in-use`, `unix-missing`, `unix-host`, `datagram-local` and `seqpacket*`
  rows of `par-network-connect` and `par-net3-sockets` signal, and
  `network-subfeatures` answers nil for the local family.
- Name lookup is synchronous (as in GNU on Windows), so `:nowait` lookup rows
  of `par-net3-sockets` connect or signal at once instead of failing later.
- A datagram socket which was not bound has no local address (nil, not
  `[0 0 0 0 0]`).
- The resolver's texts are Windows' own: `1.2.3.4/80` says "Name or service not
  known" rather than "Address family for hostname not supported", and
  "localhost" gives one address, not two.
- The first TLS connection keeps one more file descriptor (seen under Wine;
  it is opened once, not per connection).
- Messages use `grave' quoting, because the quote style follows what the
  console's code page can display.
- `(length CHAR-TABLE)` answers 8, the length of the vector which holds it; GNU 31.1 answers 4194304 (r201, row `par-native-globals-direct`).
- Interpreted (not compiled) code calls `+`, `<` and the other fixnum builtins without looking at a redefinition by `fset`; byte code and native code honour it.

- `debug-on-signal' (r204): the debugger is called at the signal as in GNU.  Places in the runtime which catch an error
  internally and go on (`load', reading from a string and others) are guarded only in the trial parse of the reader, so
  with `debug-on-signal' and `debug-on-error' non-nil the debugger may be called for an error which GNU never raises.
  Main thread only.
