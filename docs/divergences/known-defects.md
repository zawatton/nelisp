# Known GNU compatibility defects

### GNU-CL-HEAD-FIELDS

`cl-defmethod` will dispatch `(head VALUE ...)` on `VALUE` and accept the trailing fields during expansion. [GNU Emacs 31.1 cl-generic.el:1405–1415](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/lisp/emacs-lisp/cl-generic.el#L1405-L1415)

### GNU-CL-METHOD-QUALIFIERS

`cl-defmethod` will retain custom qualifiers at expansion and let `cl-generic-combine-methods` determine their meaning. [GNU Emacs 31.1 cl-generic.el:567–574,595–598](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/lisp/emacs-lisp/cl-generic.el#L567-L598)

### GNU-NETWORK-PEER-METADATA

`make-network-process` will obtain the accepted peer's host and port from the socket, include both in the child name returned by `process-name`, and include the host in the GNU acceptance and open callback text. [GNU Emacs 31.1 process.c:5019–5042,5172–5180](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/process.c#L5019-L5180)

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

### current-column-invisible-text

`(progn (insert "abcdef") (put-text-property 2 4 'invisible t) (goto-char 6) (current-column))` answers 5. GNU Emacs does not count invisible characters and answers 3.

### labeled-restriction-widen

In `(with-restriction 2 4 :label 'x (widen) (list (point-min) (point-max)))`, NeLisp's `widen` removes the labeled restriction and answers `(1 7)` for a buffer of six characters; GNU Emacs answers `(2 4)`.
### coding-cjk-charsets-missing

`(encode-coding-string "中" 'big5)` gives bytes in GNU Emacs. NeLisp signals `coding-system-error` for big5, gb2312, gbk, gb18030, euc-kr and utf-7. The Japanese codecs also lack some JIS characters: `(encode-coding-string "€" 'shift_jis)` differs.

### coding-raw-bytes-iso2022-utf16

Raw bytes such as `"\x80\xff"` do not round-trip as in GNU Emacs through iso-2022-jp, euc-jp and utf-16. `(decode-coding-string "\e$B$\"\e(B" 'iso-2022-jp)` does not report the line-end type in `last-coding-system-used`, and utf-16 decoding of an odd number of bytes differs.

### coding-detection-order

`(detect-coding-string "\244\242")` lists `emacs-mule-unix` after `iso-latin-1-unix`; GNU Emacs does not list it. `undecided` detection of a string with a UTF-16 BOM differs.

### autosave-modified-flag

After `(do-auto-save)`, `(buffer-modified-p)` is `autosaved` in GNU Emacs and t in NeLisp: there is no auto-save modification tick.

### call-process-directory-program

`(call-process ".")` signals `(file-error "Searching for program" "Is a directory" ".")` in GNU Emacs and `file-missing` in NeLisp.

### insert-file-contents-cut-character

`insert-file-contents` of a byte range that cuts a multibyte character detects a coding system for the fragment in GNU Emacs; NeLisp decodes it as UTF-8.

### interpreted-closure-env-order-oclosure-slots

`(let ((i 44)) (oct--fst (oclosure-lambda (oct (fst 1) (snd 2)) () (list fst i snd))))`
answers 1 on GNU and 44 here. `oclosure--get` indexes the closure's
environment, and GNU (through `cconv-make-interpreted-closure`) puts the slot
variables named by the body's leading `(if t nil SLOT...)` first; the native
capture does not order them. Seen in oclosure-tests.el (3 tests). The fix
belongs in the native closure capture (lisp/nelisp-cc-sf-lambda.el).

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
