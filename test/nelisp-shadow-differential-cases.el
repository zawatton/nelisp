;;; nelisp-shadow-differential-cases.el --- native vs prelude, same answers -*- lexical-binding: nil; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Expressions exercising names the standalone provides natively AND the
;; prelude redefines unconditionally, so loading the prelude replaces the
;; native implementation with an Elisp one.  `make
;; standalone-reader-shadow-smoke' evaluates this file twice -- once as-is,
;; once with the prelude loaded first -- and requires the two results to be
;; identical.
;;
;; Measured 2026-08-19: 70 of the 245 `shared-shadowing' names in
;; docs/emacs-compat-table.txt are also in the standalone's native builtin
;; list, and 10 of those are defined in the prelude, which is the set both
;; halves of a run can actually reach.  Nothing here diverged when the file
;; was written; the point is that it stays that way.
;;
;; The class is not hypothetical.  Three defects on 2026-08-19 were an
;; unconditional definition landing on a working one: `provide'/`featurep'
;; fset over the native builtins while `require' stayed native, a
;; `string-match-p' that recognised five literal regexps and answered nil to
;; everything else, and an `error-message-string' that dropped the error
;; symbol.  Each was found by hand, late, a long way from where it was
;; introduced.  A differential is how a machine finds the next one.
;;
;; When comparing this file's value against stock Emacs by hand, wrap it so
;; NeLisp prints through `format "%S"' as Emacs does:
;;
;;   (princ (format "%S\n" (progn <this file>)))
;;
;; Reading the runtime's own value echo instead compares Emacs's printer
;; against a DIFFERENT NeLisp printer -- the native `nelisp--repr' -- and
;; that one does not escape a backslash inside a nested string, so
;; (prin1-to-string (intern "12")) shows as "\\12" from one and "\\\\12"
;; from the other while the value is byte-identical.  An hour went into
;; that mirage on 2026-08-19.  The echo gap is a real divergence and is its
;; own item; it is just not what these cases are about.
;;
;; Add a case when a prelude definition starts covering more ground, and
;; keep every expression answerable by BOTH implementations -- an expression
;; only the prelude can evaluate proves nothing about agreement.

;;; Code:

(list
 ;; GNU's one empty vector is shared by the reader and constructors.
 (list (eq [] []) (eql (vector) (vector))
       (eql (make-vector 0 0) (make-vector 0 1))
       (eq [] (vector)))
 (equal (record 'parity9 '(1 2) (record 'inner 3))
        (record 'parity9 '(1 2) (record 'inner 3)))
 (condition-case err (aset '(1 2) 0 0) (wrong-type-argument err))
 (condition-case err (aref 5 0) (wrong-type-argument err))
 ;; Bytecode cdr returns the contained WORD, preserving the tail's identity.
 ;; An address of the cdr slot is not a Lisp value and breaks the next car.
 (let ((tail-code (make-byte-code 257 (unibyte-string 137 65 135) [] 2))
       (cadr-code (make-byte-code 257 (unibyte-string 137 65 64 135) [] 2))
       (safe-code (make-byte-code 257 (unibyte-string 137 163 135) [] 2))
       (pair (list 'first 'second)))
   (list (eq (funcall tail-code pair) (cdr pair))
         (funcall cadr-code pair)
         (funcall safe-code [])
         (funcall cadr-code nil)))
 ;; Doc 216 S4: tagged vectorlikes retain shared children, parent/extra
 ;; edges and lexical/frame roots across repeated precise collections.
 ;; Disable conservative native-stack scanning before graph construction;
 ;; unwind cleanup restores it for the following corpus forms.
 (progn
   (put 'whv-parity-table 'char-table-extra-slots 1)
   (unwind-protect
       (progn
         (when (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 28))
         (eval
          '(let* ((type (make-symbol "whv-record-type"))
                  (reader
                   (let* ((shared (vector (cons 'seed nil) 17))
                          (object (make-record type 2 nil))
                          (parent (make-char-table 'whv-parent shared))
                          (table (make-char-table 'whv-parity-table nil))
                          (pair (cons shared object)))
                     (aset object 1 shared)
                     (aset object 2 table)
                     (set-char-table-parent table parent)
                     (set-char-table-extra-slot table 0 (vector object shared))
                     (aset table 97 shared)
                     (aset table 144470 pair)
                     (aset table 200 table)
                     (lambda (operation)
                       (when (eq operation 'change)
                         (aset object 0 17)
                         (aset object 1 nil)
                         (unless (and (eq (aref object 0) 17) (null (aref object 1)))
                           (error "WHV record mutation before GC: %S %S"
                                  (aref object 0) (aref object 1)))
                         (garbage-collect)
                         (unless (and (eq (aref object 0) 17) (null (aref object 1)))
                           (error "WHV record mutation after GC: %S %S"
                                  (aref object 0) (aref object 1)))
                         (aset object 0 type)
                         (aset object 1 shared)
                         (aset (aref object 1) 1 29)
                         (setcar (aref shared 0) 'changed))
                       (list (eq (aref object 0) type)
                             (eq (car pair) (aref object 1))
                             (eq (cdr pair) object)
                             (eq (aref table 97) shared)
                             (eq (aref table 98) shared)
                             (eq (aref table 144470) pair)
                             (eq (aref table 200) table)
                             (eq (aref (char-table-extra-slot table 0) 0) object)
                             (eq (aref (char-table-extra-slot table 0) 1) shared)
                             (eq (catch 'whv-result (throw 'whv-result shared)) shared)
                             (eq (apply #'identity (list (aref object 1))) shared)
                             (funcall (lambda (frame-value)
                                (garbage-collect)
                                (eq frame-value pair)) pair)
                             (aref shared 1) (car (aref shared 0)))))))
             (dotimes (_ 4) (garbage-collect))
             (funcall reader 'change)
             (dotimes (_ 4) (garbage-collect))
             (list (funcall reader 'read)
                   (condition-case e (aref (vector 17) 3) (error e))
                   (condition-case e (make-vector -1 nil) (error e))
                   (condition-case e (char-table-subtype 17) (error e))
                   (condition-case e (aref (make-record 'whv-bounds 1 nil) -1) (error e))
                   (condition-case e (aref (make-record 'whv-bounds 1 nil) 2) (error e))
                   (condition-case e (unibyte-string []) (error e))
                   (condition-case e (char-table-range (make-char-table 'x nil) (cons [] 65)) (error e))
                   (condition-case e (char-table-range (make-char-table 'x nil) (cons 65 [])) (error e))))
          t)
         )
     (when (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 29))))
 ;; Doc 216 S1: legacy WORDs/views preserve shared identity and mutation
 ;; across cons, vector and record boundaries, including a collecting form.
 (let* ((text (copy-sequence "ab"))
        (symbol (make-symbol "heap-accessor"))
        (tail (cons 17 nil))
        (head (cons text tail))
        (vector (vector head tail symbol))
        (record (record 'heap-accessor vector 1.25 2305843009213693952)))
   (setcar tail -17)
   (aset text 0 122)
   (garbage-collect)
   (list (eq (cdr head) tail) (eq (aref vector 1) tail)
         (eq (aref record 1) vector) (eq (aref vector 2) symbol)
         (car (cdr head)) (car head) (symbol-name symbol)
         (aref record 2) (aref record 3)))
 ;; Truth predicates consume the returned WORD after a collecting form.
 (list (if (progn (garbage-collect) nil) 'wrong 'nil-result)
       (if (progn (garbage-collect) 0) 'integer-result 'wrong)
       (catch 'abi-truth-exit (if (throw 'abi-truth-exit 'thrown) t nil)))
 ;; Hash mutators retain the input WORD; nthcdr can return an immediate tail.
 (let ((table (make-hash-table :test 'eq)) (value (vector nil t -7)))
   (list (eq (puthash 'word value table) value)
         (eq (gethash 'word table) value)
         (puthash 'word 0 table) (gethash 'word table 'missing)
         (nthcdr 1 '(a . 0)) (butlast '(nil t 0 -7) 2)))
 ;; Equal text has distinct eq identities; deletion reuses GNU's free slot.
 (let ((table (make-hash-table :test 'eq :size 1))
       (a (copy-sequence "hash-key")) (b (copy-sequence "hash-key"))
       (c (copy-sequence "hash-key")) order)
   (puthash a 'first table)
   (puthash b 'second table)
   (remhash a table)
   (puthash c 'third table)
   (maphash (lambda (_key value) (setq order (cons value order))) table)
   (list (hash-table-count table) (gethash a table 'missing)
         (gethash b table) (gethash c table) (nreverse order)))
 ;; Cleanup and :success evaluation retain the protected object's WORD.
 (let ((saved (vector nil t -7 "saved")))
   (list (eq saved (unwind-protect saved (garbage-collect)))
         (eq saved (condition-case value saved (:success (garbage-collect) value)))
         #'0 #'-7))
 ;; Canonical names are selected as immediate WORDs before symbol allocation.
 (let ((name (make-symbol "nil")))
   (list (eq (intern "nil") nil) (eq (intern "t") t)
         (eq (intern-soft "nil") nil) (eq (intern-soft "t") t)
         (symbol-name name) (eq name nil)
         (aref [nil t -7] 2)))
 ;; Reader WORDs preserve immediates and read-label identity across recursion.
 ;; GNU string streams skip lazy docstrings through U+001F, not by byte count.
 (car (read-from-string (concat "#@3 ignored text" (string 31) " 42")))
 (condition-case err (read-from-string "#[nil]") (error err))
 (let* ((values (car (read-from-string "(nil t -7 [nil t 9] . tail)"))))
   (list (car values) (cadr values) (nth 2 values) (aref (nth 3 values) 2)
         (cdr (cdr (cdr (cdr values))))))
 (let* ((values (car (read-from-string "(#1=(a . b) #1#)"))))
   (list (equal (car values) '(a . b)) (eq (car values) (cadr values))))
 ;; Evaluated arguments preserve order and previously produced values across GC.
 (let ((abi-argument-order nil))
   (list (list (progn (setq abi-argument-order (cons 1 abi-argument-order))
                      (copy-sequence "first"))
               (progn (garbage-collect)
                      (setq abi-argument-order (cons 2 abi-argument-order)) nil)
               (progn (setq abi-argument-order (cons 3 abi-argument-order)) t))
         abi-argument-order))
 ;; Function-cell WORDs distinguish missing/nil from invalid integers.
 (let ((symbol (make-symbol "abi-function-word-parity")))
   (unwind-protect
       (list (condition-case error (funcall symbol) (error (car error)))
             (progn (fset symbol 0)
                    (condition-case error (funcall symbol) (error (car error))))
             (progn (fset symbol -1)
                    (condition-case error (funcall symbol) (error (car error))))
             (progn (fset symbol nil)
                    (condition-case error (funcall symbol) (error (car error))))
             (progn (fset symbol 'car) (funcall symbol '(19)))
             (apply symbol '((23))))
     (fmakunbound symbol)))
 ;; GNU Fapply spreads leading arguments and the final list before Ffuncall.
 ;; Keep builtin values, proper-list operands and error payloads in the corpus.
 (let ((tail '(2 9)) (parts '("a" "b")))
   (list (apply #'max -1 tail)
         (apply #'concat parts)
         (funcall (symbol-function 'append) '(a) '(b))
         (assoc 'b '((a . 1) (b . 2)))
         (alist-get 'b '((a . 1) (b . 2)))
         (condition-case error (apply #'max '(1 bad-number))
           (error (list (car error) (cdr error))))))
 ;; Argument WORD reads retain immediate tags and negative integer payloads.
 (mapcar (lambda (value)
           (list (car (list value)) (cdr (cons 'head value))
                 (nth 0 (list value))))
         '(nil t -8 0 1000 "word"))
 ;; Reader word producers retain immediate, heap, and quoted leaf values.
 (mapcar #'read '("17" "-9" "2305843009213693952" "nil" "t"
                  "word" "\"text\"" "?A" "#xFF" "1.5" "'(1 . t)"))
 ;; Word-valued function-cell lookup preserves nil, aliases and immediates.
 (let ((symbol (make-symbol "abi-function-cell")))
   (list (symbol-function symbol)
         (progn (fset symbol 'car) (symbol-function symbol))
         (progn (fset symbol 9) (symbol-function symbol))
         (fboundp symbol)
         (progn (fmakunbound symbol) (symbol-function symbol))))
 ;; Regex fast plans retain greedy captures and notice mutable pattern text.
 (let ((case-fold-search nil) (pattern (copy-sequence "file")))
   (let ((hit (string-match "\\`\\(.*\\)\\(a\\|ba\\)\\'" "ba")))
     (list hit (match-beginning 1) (match-end 1)
           (match-beginning 2) (match-end 2)
           (progn (string-match pattern "file")
                  (aset pattern 0 ?m)
                  (list (string-match pattern "file")
                        (string-match pattern "mile"))))))
 ;; Backtrace locals must traverse small alist frames as well as table frames.
 (let ((activation-local 7))
   (cdr (assq 'activation-local (backtrace--locals 1 'backtrace--locals))))
 ;; Float steps use the same typed writer as binary float arithmetic.
 (list (1+ 2.5) (1- 2.5) (1+ -2.5) (1- -2.5))
 ;; The protected form and handler can both collect. Their error/body slot
 ;; must remain live through success, a caught signal and a propagated throw.
 (list
  (condition-case nil (progn (garbage-collect) 'completed) (error 'unexpected))
  (condition-case problem (progn (garbage-collect) (signal 'error '(payload)))
    (error (garbage-collect) problem))
  (catch 'cc-root-exit
    (condition-case nil (progn (garbage-collect) (throw 'cc-root-exit 'thrown))
      (error 'unexpected))))
 ;; A same-face neighbor can still change another property; gaps and reverse
 ;; scans must use the character before POSITION on the backward path.
 (let ((s (make-string 12 ?x)))
   (put-text-property 2 5 'face 'a s)
   (put-text-property 5 8 'face 'a s)
   (put-text-property 5 8 'other t s)
   (put-text-property 10 12 'face 'b s)
   (list (next-single-property-change 3 'face s)
         (next-property-change 3 s)
         (previous-single-property-change 7 'face s)
         (previous-property-change 7 s)
         (next-property-change 8 s)
         (previous-property-change 10 s)
         (next-property-change 3 s 4)
         (previous-property-change 7 s 6)))
 ;; Ordinary defvaralias calls must honor their installed Lisp function cell.
 (let ((was (fboundp 'defvaralias))
       (old (and (fboundp 'defvaralias) (symbol-function 'defvaralias))))
   (unwind-protect
       (progn
         (defalias 'defvaralias (lambda (a b &optional doc) (list a b doc)))
         (list (defvaralias 'route-a 'route-b "doc")
               (funcall 'defvaralias 'route-a 'route-b "doc")))
     (if was (defalias 'defvaralias old) (fmakunbound 'defvaralias))))
 ;; Missing operands must signal before the native list-search body reads them.
 (condition-case err (memq) (wrong-number-of-arguments err))
 (condition-case err (member nil) (wrong-number-of-arguments err))
 (condition-case err (assq nil nil nil) (wrong-number-of-arguments err))
 ;; AOT operand sequencing: later mutation must not precede an earlier read.
 (let ((x 7) trace)
   (list (+ x (progn (setq x 5) x))
         (+ (progn (push 7 trace) 7) (progn (push 5 trace) 5))
         trace))
 ;; P3: the guarded numeric lowering retains float and fixnum-overflow results.
 (let ((add (make-byte-code 514 (unibyte-string 1 1 92 135) [] 4)))
   (and (= (funcall add 3 2) 5)
        (= (funcall add 1.25 2.5) 3.75)
        (= (funcall add 2305843009213693951 2) 2305843009213693953)))
 ;; U8n: VM handlers share catch identity and raise-time no-catch with Lisp.
 (let* ((tag (vector 'u8n-shadow))
        (fn (make-byte-code
             0 (unibyte-string 192 50 8 0 193 32 48 135 135)
             (vector tag (lambda () (garbage-collect) (throw tag 'caught))) 1)))
   (eq (funcall fn) 'caught))
 (let ((fn (make-byte-code
            0 (unibyte-string 192 49 8 0 193 32 48 135 135)
            (vector 'no-catch (lambda () (throw nil 'missing))) 1)))
   (equal (funcall fn) '(no-catch nil missing)))
 ;; Native variable redirects preserve constants and uninterned identity.
 (let ((alias (make-symbol "nil-target")))
   (list (defvaralias alias nil) (boundp alias) (symbol-value alias)
         (indirect-variable alias)))
 (let ((a (make-symbol "same")) (b (make-symbol "same")) (other (make-symbol "same")))
   (set b 7) (defvaralias a b) (set a 9)
   (list (eq (indirect-variable a) b) (symbol-value b) (boundp other)
         (condition-case e (defvaralias b a)
           (cyclic-variable-indirection (eq (cadr e) a)))))
 ;; U7a: aliases bind the canonical dynamic cell, including a void target.
 (let ((target (intern "u7a-shadow-target"))
       (alias (intern "u7a-shadow-alias")))
   (set target nil)
   (makunbound target)
   (defvaralias alias target)
   (let ((fn (make-byte-code 257 (unibyte-string 24 8 41 135) (vector alias) 1)))
     (list (funcall fn 'inside) (boundp target))))
 ;; A quit from a dynamic callee removes the bytecode binding, preserving the
 ;; caller's value and the original condition data.
 (let* ((name (intern "frame-cost-shadow-special"))
        (callee (lambda () (signal 'quit '(frame-cost))))
        (fn (make-byte-code 257 (unibyte-string 24 193 32 41 135)
                            (vector name callee) 1)))
   (set name 'outside)
   (list (condition-case err (funcall fn 'inside) (quit err))
         (symbol-value name)))
 ;; Extended stack references preserve a full boxed slot, including identity.
 (let ((value (vector 'rooted-cfg)))
   (and (eq (funcall (make-byte-code 257 (unibyte-string 6 0 135) [] 2) value) value)
        (eq (funcall (make-byte-code 257 (unibyte-string 7 0 0 135) [] 2) value) value)))
 ;; The canonical entry-backedge bytecode terminates after consuming the list.
 (null (funcall (make-byte-code 257
                               (unibyte-string 137 131 8 0 65 130 0 0 135) [] 2)
                '(one two three four)))
 ;; Template's minimal copy/Cons protocol consumes the same GNU stack bank.
 (let* ((shared (vector 11))
        (fn (make-byte-code 514 (unibyte-string 1 1 66 135) [] 4))
        (result (funcall fn shared shared)))
   (aset shared 0 19)
   (and (eq (car result) shared) (eq (cdr result) shared)
        (= (aref (car result) 0) 19)))
 ;; Generic evaluator arguments preserve nested mutable aliases.
 (let* ((shared (vector 11))
        (input (cons shared shared))
        (result (funcall (lambda (x) (cons (car x) (cdr x))) input)))
   (aset shared 0 19)
   (and (eq (car result) (cdr result)) (= (aref (car result) 0) 19)))
 ;; Directory existence must use the target's access operation.  Darwin's
 ;; former ENOSYS stub made both checks false and hid host helper executables.
 (list (file-exists-p ".") (file-directory-p "."))
 ;; A symbolic `fset' definition is the raw function cell and must follow a
 ;; later redefinition of its target when called indirectly.
 (let* ((suffix (number-to-string (random 1000000000)))
        (target (intern (concat "shadow-fset-target-" suffix)))
        (alias (intern (concat "shadow-fset-alias-" suffix)))
        (old-target-bound (fboundp target))
        (old-alias-bound (fboundp alias))
        (old-target (and old-target-bound (symbol-function target)))
        (old-alias (and old-alias-bound (symbol-function alias)))
        (returned nil) (stored nil) (before nil) (after nil))
   (unwind-protect
       (progn
         (fset target 'identity)
         (setq returned (fset alias target)
               stored (symbol-function alias)
               before (funcall alias 42))
         (fset target 'ignore)
         (setq after (funcall alias 42))
         (list (eq returned target) (eq stored target) before after))
     (if old-target-bound (fset target old-target) (fmakunbound target))
     (if old-alias-bound (fset alias old-alias) (fmakunbound alias))))
 ;; The rest of Darwin's path/stat layer was ENOSYS too until v1.3.1 -- stat,
 ;; lstat, rename, readlink, opendir/getdents and utimes all answered -38, so
 ;; `file-attribute-size' returned a negative errno as a SIZE and
 ;; `rename-file' reported "No such file or directory" about a file that was
 ;; on disk.  Every value here is DERIVED, never a path: a temp name differs
 ;; between two runs and between two runtimes, while a byte count, a rename
 ;; round-trip and a sorted basename list do not.  Answers (10 10 nil t
 ;; ("beta")) in stock Emacs 30.2 and in the standalone alike, measured
 ;; 2026-09-12 on macos 26.6.2 arm64.
 ;;
 ;; A size read at the wrong struct offset is the specific mistake this
 ;; catches: Darwin's `struct stat' is 144 bytes like Linux's, and Linux's
 ;; st_size offset 48 is Darwin's st_mtimespec.tv_sec, so a layout slip
 ;; returns a Unix timestamp here instead of 10.
 (let* ((dir (make-temp-file "nelisp-parity-fs-" t))
        (a (concat dir "/alpha"))
        (b (concat dir "/beta"))
        (size-before nil) (size-after nil)
        (gone nil) (present nil) (names nil))
   (with-temp-file a (insert "0123456789"))
   (setq size-before (file-attribute-size (file-attributes a)))
   (rename-file a b t)
   (setq size-after (file-attribute-size (file-attributes b)))
   (setq gone (file-exists-p a))
   (setq present (file-exists-p b))
   (setq names (sort (delete "." (delete ".." (directory-files dir))) #'string<))
   (delete-file b)
   (delete-directory dir)
   (list size-before size-after gone present names))
 ;; Exercise varied small allocations while preserving their payloads across
 ;; collection; allocator bucket-search changes must not alter live strings.
 (let ((items (make-vector 58 nil)) (i 0))
   (while (< i 58)
     (aset items i (make-string (+ 16 (* i 8)) 65))
     (setq i (1+ i)))
   (garbage-collect)
   (list (length items) (length (aref items 0))
         (length (aref items 57)) (aref (aref items 57) 471)))
 ;; Keep the zero-count and multi-byte repeat cases in the native/prelude
 ;; differential corpus too.  The former exercises the repeat base case; the
 ;; latter checks that one repeated codepoint remains one character at every
 ;; sampled position.
 (list (= (length (make-string 0 65)) 0)
       (let ((s (make-string 3 12354)))
         (list (length s) (aref s 0) (aref s 1) (aref s 2))))
 ;; Environment is a cross-substrate boundary: the hosted and standalone
 ;; implementations must agree for a present value, an explicitly empty
 ;; value, and an absent name.  Save and restore the two temporary names so
 ;; this remains valid in standalone, whose environment API has no Emacs
 ;; `process-environment' variable to dynamically bind.  Compare PATH's
 ;; presence rather than its runner-specific contents.
 (let* ((name "NELISP_SHADOW_ENV_MISSING_20260911")
        (old (getenv name)))
   (unwind-protect
       (progn
         (setenv name nil)
         (list (stringp (getenv "PATH")) (getenv name)))
     (setenv name old)))
 (let* ((name "NELISP_SHADOW_ENV_EMPTY_20260911")
        (missing "NELISP_SHADOW_ENV_MISSING_20260911")
        (old (getenv name))
        (old-missing (getenv missing)))
   (unwind-protect
       (progn
         (setenv name "")
         (setenv missing nil)
         (list (getenv name) (getenv missing)))
     (setenv name old)
     (setenv missing old-missing)))
 ;; Doc 200 P2: the standalone must distinguish raw-byte strings from UTF-8
 ;; strings while keeping ASCII equality representation-independent.  Keep
 ;; every result derived: returning a raw-byte string here would compare the
 ;; two printers instead of the string semantics.
 (equal (unibyte-string 227 129 130) "あ")
 ;; Mixed byte representations use distinct ordering/equality contracts.
 (let ((u (unibyte-string 233))
       (r (string-as-multibyte (unibyte-string 233))))
   (list (compare-strings u nil nil "é" nil nil)
         (compare-strings u nil nil r nil nil)
         (string-lessp u "é") (string-lessp "é" u)
         (string= u r) (string-prefix-p u r)))
 (append (unibyte-string 200 201 202) nil)
 (append "あ" nil)
 (list (multibyte-string-p (unibyte-string 200 201))
       (multibyte-string-p "abc")
       (multibyte-string-p "あ"))
 (equal "abc" (unibyte-string 97 98 99))
 (let ((u (unibyte-string 200 201 202)))
   (list (length u) (string-bytes u) (aref u 0) (elt u 1)))
 (append (concat (unibyte-string 200) "a") nil)
 (append (substring (unibyte-string 200 201) 0 1) nil)
 (append (copy-sequence (unibyte-string 200 201)) nil)
 (append (upcase (unibyte-string 200 97)) nil)
 (append (downcase (unibyte-string 200 65)) nil)
 (vconcat (unibyte-string 200 201))
 (append (format "%s" (unibyte-string 200)) nil)
 (mapcar #'identity (unibyte-string 200 201))
 (append (mapconcat (lambda (c) (unibyte-string c))
                    (unibyte-string 200 201)
                    (unibyte-string 44))
         nil)
 (mapcar (lambda (s) (append s nil))
         (split-string (concat (unibyte-string 200) ","
                               (unibyte-string 201))
                       ","))
 (string= (unibyte-string 227 129 130) "あ")
 (= (sxhash-equal (unibyte-string 97 98 99)) (sxhash-equal "abc"))
 (= (sxhash (unibyte-string 97 98 99)) (sxhash "abc"))
 (list (multibyte-string-p (substring (unibyte-string 200) 0 1))
       (multibyte-string-p (copy-sequence (unibyte-string 200)))
       (multibyte-string-p (upcase (unibyte-string 200 97)))
       (multibyte-string-p (concat (unibyte-string 200) "a"))
       (multibyte-string-p (format "%s" (unibyte-string 200))))
 (append (string-as-multibyte (unibyte-string 227 129 130)) nil)
 (append (string-as-unibyte "あ") nil)
 (append (string-to-unibyte "abc") nil)
 (append (string-make-unibyte "abc") nil)
 (list (multibyte-string-p
        (string-as-multibyte (unibyte-string 227 129 130)))
       (append (string-to-multibyte (unibyte-string 65)) nil)
       (append (string-make-multibyte (unibyte-string 65)) nil))
 (condition-case e
     (string-to-unibyte "あ")
   (error (list (car e) (cadr e))))
 ;; format
 (format "%s-%d" "x" 7) (format "%S" '(1 . 2)) (format "%5.2f" 1.5)
 (format "%c%%" 65) (format "%-4s|" "ab")
 (format "%s:%d:%s:%s:%s" "abc" -42 'hello nil t)
 (format "%#.8x" 18446744073709551617)
 (let* ((fmt (propertize "a%sZ" 'face 'bold))
        (value (format fmt (propertize "bcd" 'help-echo "arg"))))
   (list (substring-no-properties value)
         (mapcar (lambda (i) (text-properties-at i value)) '(0 1 2 3 4))))
 ;; substring, including the negative and empty edges
 (substring "abcdef" 1 3) (substring "abcdef" -2) (substring "abc" 0 0)
 (substring "abcdef" 2) (substring "abcdef" 0 -3)
 ;; T95: substring accepts the one-past-end cursor, while aref/aset must
 ;; still reject that same cached char index.  Mix traversal directions and
 ;; copy/alias mutation so both native and prelude paths keep the distinction.
 (let* ((s "aあbいc")
        (alias s)
        (copy (copy-sequence s))
        (end (length s)))
   (substring s end end)
   (aset alias 0 ?z)
   (aset copy 2 ?x)
   (list (mapcar (lambda (i) (aref s i)) '(0 1 4 2 3))
         (aref alias 0) (aref copy 0) (aref copy 2) (aref s 2)
         (condition-case nil (progn (aref s end) 'missed)
           (args-out-of-range 'signalled))
         (condition-case nil (progn (aset s end ?q) 'missed)
           (args-out-of-range 'signalled))))
 ;; string=
 (string= "a" "a") (string= "a" "b") (string= "" "")
 ;; the rounding family: sign matters, and each rounds a different way
 (floor 7 2) (floor -7 2) (floor 7) (ceiling 7 2) (ceiling -7 2)
 (truncate 7 2) (truncate -7 2) (truncate 7) (mod 7 2) (mod -7 2) (mod 7 -2)
 ;; equal: structure, not identity, and 1 is not 1.0
 (equal '(1 (2 3)) '(1 (2 3))) (equal "a" "a") (equal [1 2] [1 2]) (equal 1 1.0)
 (equal nil nil) (equal '(1 . 2) '(1 . 2))
 ;; Shared subtrees compare by identity; independent mutable copies still
 ;; compare structurally after a nested edit.
 (let* ((tree (list (vector 1 (list 2 3))))
        (other (list (vector 1 (list 2 3))))
        (before (list (equal tree tree) (equal tree other))))
   (setcar (aref (car other) 1) 9)
   (append before (list (equal tree other) (equal tree tree))))
 ;; Byte-code objects compare every slot, including constants nested in lists.
 (let ((a (make-byte-code 514 (unibyte-string 1 135) [] 3))
       (b (make-byte-code 514 (unibyte-string 1 135) [] 3))
       (c (make-byte-code 514 (unibyte-string 1 135) [] 4)))
   (list (equal a b) (equal a c) (equal (list a) (list b))
         (equal (vector a) (vector b))
         (equal a (vector 514 (unibyte-string 1 135) [] 3))))
 ;; A native negative must still reach the Lisp array and marker rules.
 (list (equal (list [1 [2]]) (list [1 [2]]))
       (equal (list (bool-vector t nil)) (list (bool-vector t nil)))
       (equal (bool-vector t nil) (bool-vector nil t))
       (equal (bool-vector t nil) [t nil]))
 (with-temp-buffer
   (insert "abc")
   (let ((a (copy-marker 2)) (b (copy-marker 2 t)) (different (copy-marker 1)))
     (list (equal a b) (equal (list a) (list b)) (equal a different)
           (progn (set-marker a nil) (set-marker b nil) (equal a b)))))
 ;; Preserve record identity and different-content answers too; the fresh
 ;; same-content pair also exposes the existing standalone record divergence.
 (let ((same (record 'shadow-equal 7)))
   (list (equal same same) (equal (list same) (list same))
         (equal (record 'shadow-equal 7) (record 'shadow-equal 8))
         (equal (record 'shadow-equal 7) (record 'shadow-equal 7))))
 (let ((a (string-to-number "0.0e+NaN")) (b (string-to-number "0.0e+NaN")))
   (list (equal 1.5 1.5) (equal a b) (equal a a) (equal (list a) (list b))
         (equal 0.0 -0.0) (equal -0.0 -0.0) (equal 1.0 1)))
 (list (equal (string-as-unibyte "ab") (concat "ab" ""))
       (equal (unibyte-string 233) (string 233))
       (equal (propertize "ab" 'face 'bold) (propertize "ab" 'face 'italic)))
 (let ((a (make-interpreted-closure '(x) '((+ x y)) '((y . 7))))
       (b (make-interpreted-closure '(x) '((+ x y)) '((y . 7))))
       (c (make-interpreted-closure '(x) '((- x y)) '((y . 7)))))
   (list (equal a b) (equal a c) (equal (list a) (list b))))
 ;; Bool-vectors: packed literals use low-bit-first bytes, constructors are
 ;; mutable, and the type survives the sequence/printer surface.  These
 ;; values are intentionally derived through ordinary operations so the
 ;; corpus catches a representation mismatch as well as a reader mismatch.
 (let ((v #&9"\001\002"))
   (list (bool-vector-p v) (length v)
         (aref v 0) (aref v 1) (aref v 8)
         (progn (aset v 8 t) (aref v 8))
         (arrayp v) (sequencep v)
         (equal v #&9"\001\003")))
 (let ((v (make-bool-vector 7 t)))
   (list (bool-vector-p v) (length v) (aref v 6)
         (progn (aset v 3 nil) (aref v 3))
         (equal v #&7"\177")))
 (format "%S" #&0"")
 (format "%S" #&7"\377")
 (format "%S" (bool-vector nil 0 t "x"))
 (list (condition-case e (make-bool-vector t nil) (error (list (car e) (cadr e))))
       (condition-case e (make-bool-vector 1.0 nil) (error (list (car e) (cadr e))))
       (condition-case e (aref #&7"x" t) (error (list (car e) (cadr e))))
       (condition-case e (aset #&7"x" 7 t) (error (list (car e) (cadr e)))))
 (condition-case e (read-from-string "#&7 \"x\"")
   (error (list (car e) (cadr e))))
 (condition-case e (read-from-string "#&+7\"x\"")
   (error (list (car e) (cadr e))))
 (list (condition-case e (make-bool-vector) (error (list (car e) (cadr e))))
       (condition-case e (bool-vector-p) (error (list (car e) (cadr e))))
       (condition-case e (aref #&7"x" 7) (error (list (car e) (cadr e)))))
 ;; natnump
 (natnump 3) (natnump 0) (natnump -1) (natnump "x")
 ;; A leading string is a docstring only when something follows it.  When it
 ;; is the whole body it IS the body -- `(defun f () "hello")' answered nil
 ;; until 2026-08-19, in both the prelude stripper and the native `defun'
 ;; the evaluator actually dispatches.  All four edges, because getting one
 ;; right by breaking another is the easy failure here.
 (progn (defun nl-diff-a () "only") (nl-diff-a))
 (progn (defun nl-diff-b () "doc" "body") (nl-diff-b))
 (progn (defun nl-diff-c (x) "doc" x) (nl-diff-c 5))
 ;; Split rather than wrapped in `progn': a call to an empty-body function
 ;; does not write its output slot, so inside a `progn' it yields whatever
 ;; the previous form left there -- `(progn (defun d () (declare ...)) (d))'
 ;; answers `d' here and nil in Emacs.  Separate list elements get separate
 ;; slots, so these two are the honest test of the declare-only body; the
 ;; slot bug is its own defect and does not belong hidden in this one.
 (defun nl-diff-d () (declare (indent 1)))
 (nl-diff-d)
 (progn (defun nl-diff-e () "doc" (declare (indent 1)) 7) (nl-diff-e))
 (progn (defmacro nl-diff-m () "mac-only") (nl-diff-m))
 ;; regexp-quote escapes exactly the eight characters Emacs's regexp syntax
 ;; treats as special.  It used to escape six more, and ( ) { } | are LITERAL
 ;; in an Emacs regexp -- the constructs are the backslashed forms -- so
 ;; escaping them built the very syntax the caller asked to be quoted away.
 ;; The match cases matter more than the strings: they are what the function
 ;; is for, and a correct-looking escape set is worthless if the engine
 ;; disagrees.
 ;; Compared with `equal' rather than returned raw, so the case turns on the
 ;; escape set rather than on how the result prints.
 ;;
 ;; (The comment here used to say `prin1' does not escape a backslash inside
 ;; a string.  That was wrong, and measuring the bytes says so: both print
 ;; \"a\\.b\\*\" as 34 97 92 92 46 98 92 92 42 34, identical.  What does
 ;; differ is the other direction -- this prints \\n and \\t where Emacs
 ;; emits a raw newline and tab -- and since both read back to the same
 ;; string, print-then-read is intact.)
 (equal (regexp-quote "(a)") "(a)")
 (equal (regexp-quote "a|b") "a|b")
 (equal (regexp-quote "a{2}") "a{2}")
 (equal (regexp-quote "a.b*") "a\\.b\\*")
 (equal (regexp-quote "[x]") "\\[x]")
 (string-match-p (regexp-quote "(a)") "x(a)y")
 (string-match-p (regexp-quote "a|b") "za|by")
 (string-match-p (regexp-quote "a.b") "zaXby")
 (string-match-p (regexp-quote "a|b") "za")
 ;; The sequence functions take the sequences Emacs takes.  `reverse' used
 ;; to walk any argument as a list, so a vector answered (nil) -- one
 ;; element, and the wrong one; `mapconcat' answered the empty string for a
 ;; vector because the walk never entered; `nreverse' signalled on a vector;
 ;; and `nconc' skipped a non-cons argument instead of making it the tail,
 ;; so the dotted-tail idiom silently lost data.
 (reverse (list 1 2 3))
 (reverse [1 2 3])
 (reverse "abc")
 (reverse nil)
 (type-of (reverse [1 2]))
 (type-of (reverse "ab"))
 (nreverse (list 1 2 3))
 (nreverse (vector 1 2 3))
 (nreverse (copy-sequence "abc"))
 ;; F2 U2b: exercise the exact GNU opcode, including byte mode and identity.
 (let ((f (make-byte-code 257 (unibyte-string 159 135) [] 1)))
   (list (string-to-list (funcall f "αβ"))
         (string-to-list (funcall f (unibyte-string 200 201)))
         (let ((v (vector 1 2 3))) (list (eq (funcall f v) v) v))))
 ;; in place for a vector, as in Emacs: the caller's object changes
 (let ((v (vector 1 2 3))) (nreverse v) v)
 ;; and NOT in place for `reverse'
 (let ((v (vector 1 2 3))) (reverse v) v)
 (mapconcat #'identity (list "a" "b") "-")
 (mapconcat #'identity ["a" "b"] "-")
 (mapconcat #'char-to-string "abc" "-")
 (mapconcat #'identity nil "-")
 (nconc (list 1 2) 3)
 (nconc (list 1) (list 2))
 (nconc nil 5)
 (nconc (list 1) nil)
 (nconc)
 ;; pcase.  The dispatcher used to build the test `t' for any pattern head
 ;; it did not recognise, so those matched EVERYTHING -- and it recognised
 ;; `backquote' while the reader spells the head `\=`', and `comma' while the
 ;; reader spells it `\=,'.  Between them, no backquote pattern was ever
 ;; matched and every backquote clause won regardless of the value.  There
 ;; are 47 of them in this tree.
 (pcase 5 (5 'five) (_ 'other))
 (pcase 6 (5 'five) (_ 'other))
 (pcase 5 (n (list 'bound n)))
 (pcase 'a ('a 'is-a) (_ 'other))
 (pcase "x" ("x" 'sx) (_ 'other))
 (pcase '(1 2) (`(,a ,b) (list a b)) (_ 'other))
 (pcase '(1) (`(,a ,b) (list a b)) (_ 'other))
 (pcase '(1 2 3) (`(,a . ,rest) (list a rest)) (_ 'other))
 (pcase 5 ((pred integerp) 'int) (_ 'other))
 (pcase "s" ((pred integerp) 'int) (_ 'other))
 ;; `app' applies and matches the result; a guard reads a binding made
 ;; earlier in the same `and'.
 (pcase 5 ((app 1+ 6) 'six) (_ 'other))
 (pcase 5 ((app 1+ 7) 'seven) (_ 'other))
 (pcase 5 ((and n (guard (> n 3))) 'big) (_ 'small))
 (pcase 2 ((and n (guard (> n 3))) 'big) (_ 'small))
 ;; File paths.  `expand-file-name' used to concatenate and stop: no `.',
 ;; no `..', no `~', no collapsing of doubled slashes, and an empty name
 ;; came back empty.  A path it produced could not be compared with `equal'
 ;; against one Emacs produced, which for a runtime meant to host an editor
 ;; is a daily defect.
 ;;
 ;; BASE is passed explicitly rather than bound with `let': `default-
 ;; directory' is not a special variable in this runtime, so a `let' around
 ;; it does not reach `expand-file-name' and the case would measure that
 ;; instead of what it is about.  (That gap is real and is its own item.)
 (expand-file-name "a/../b" "/base/dir/")
 (expand-file-name "/a/../b" "/base/dir/")
 (expand-file-name "./a" "/base/dir/")
 (expand-file-name "a" "/base/dir/")
 (expand-file-name "/x/y" "/base/dir/")
 (expand-file-name "" "/base/dir/")
 (expand-file-name "a/" "/base/dir/")
 (expand-file-name ".." "/base/dir/")
 (expand-file-name "a/./b" "/base/dir/")
 (expand-file-name "a//b" "/base/dir/")
 (expand-file-name "x" "/base/dir")
 (directory-file-name "a//")
 (directory-file-name "a/")
 (directory-file-name "/")
 (file-name-as-directory "")
 (file-name-as-directory "a")
 (file-name-as-directory "a/")
 (file-name-sans-versions "foo.txt~")
 (file-name-sans-versions "foo.txt.~1~")
 (file-name-sans-versions "a~b.txt")
 (file-name-sans-versions "foo.txt.~1~x")
 (file-name-extension "foo.txt~")
 (file-name-extension "foo.txt")
 (file-name-extension "foo")
 (file-name-extension "foo.~12~")
 ;; A call to a function with an EMPTY body used to leave its output slot
 ;; untouched, so it answered whatever the previous form had left there:
 ;; (progn 42 (f)) was 42.  Every context that reuses a slot was affected --
 ;; progn, a let body, an if branch, or, after a while -- and it was never
 ;; about `defun': an empty `lambda' did it too.  Only a top-level call and
 ;; `list', which gives each element its own slot, came out right.
 (progn (defun nl-diff-empty ()) 42 (nl-diff-empty))
 (progn "abc" (nl-diff-empty))
 (let ((x 9)) 7 (nl-diff-empty))
 (if t (progn 42 (nl-diff-empty)) 'no)
 (or nil (progn 42 (nl-diff-empty)))
 (progn 42 (funcall (lambda ())))
 (let ((n 0)) (while (< n 1) (setq n 1)) (nl-diff-empty))
 (list 42 (nl-diff-empty))
 ;; `length' used to answer a number for anything: an improper list got the
 ;; count of its cons cells, a SYMBOL got the length of its NAME -- (length
 ;; 'foo) was 3 -- and everything else got 0, so (length 5) was 0 rather
 ;; than an error.  A record was 0 too, where Emacs counts the type tag.
 ;; The tolerant counterparts Emacs provides did not exist, which is why
 ;; they are here: without them there is no way to ask about a dotted list.
 (length (list 1 2 3))
 (length nil)
 (length [1 2 3])
 (length "abc")
 (length (record 'a 1 2))
 ;; Doc 215: retain record type WORDs before materializing the inline view.
 (mapcar (lambda (type) (aref (record type nil) 0)) '(nil t 0 -7 abi-type))
 ;; Fixed record headers retain the type WORD without a trailing data slot.
 (mapcar (lambda (type)
           (mapcar (lambda (count)
                     (let* ((r (make-record type count nil)) (copy (copy-sequence r)))
                       (garbage-collect)
                       (list (aref r 0) (aref copy 0) (length copy))))
                   '(0 1 8)))
         '(nil t 17 abi-type))
 (let* ((type (list 'abi-type)) (object (record type nil))
        (saved (aref object 0)))
   (setq object nil)
   (garbage-collect)
   (equal saved type))
 (condition-case e (length '(1 2 . 3)) (error e))
 (condition-case e (length 'foo) (error e))
 (condition-case e (length 5) (error e))
 (safe-length '(1 2 . 3))
 (safe-length (list 1 2))
 (safe-length nil)
 (proper-list-p '(1 2 . 3))
 (proper-list-p (list 1 2))
 (proper-list-p nil)
 (proper-list-p 5)
 ;; `default-directory' is bound to the real working directory now.  It was
 ;; unbound, so a relative name resolved against nothing and
 ;; (expand-file-name "a") answered "/a".  The value itself cannot be a case
 ;; here -- it depends on where the test runs -- so these check the shape
 ;; and the relationship, which do not.
 ;; Only the two properties that hold in BOTH: Emacs keeps this variable in
 ;; abbreviated form, so it starts with ~ there and / here, and
 ;; (expand-file-name "a") therefore does not equal (concat
 ;; default-directory "a") in Emacs.  That the value tracks the real cwd is
 ;; checked directly instead, from four different directories, since it
 ;; cannot be a fixed case in a file.
 (and (boundp 'default-directory) (stringp default-directory))
 (eq (aref default-directory (1- (length default-directory))) ?/)
 ;; CASE-FOLD and IGNORE-CASE were accepted and ignored -- the parameters
 ;; were even named `_case-fold' and `_ignore-case' to say so -- so a caller
 ;; that asked for a case-insensitive lookup got a case-sensitive one and no
 ;; indication.  It failed on plain ASCII, not just on the non-ASCII these
 ;; still cannot fold.  `compare-strings' existed only in a file the
 ;; standalone does not load, so it was void-function.
 (assoc-string "abc" '("abc"))
 (assoc-string "ABC" '("abc") t)
 (assoc-string "ABC" '("abc") nil)
 (assoc-string "A" '((a . 1)) t)
 (assoc-string "KEY" '(("key" . 1) ("other" . 2)) t)
 (assoc-string "A" '("a" "A") t)
 (assoc-string "zzz" '("abc") t)
 (string-prefix-p "AB" "abcd" t)
 (string-prefix-p "ab" "abcd")
 (string-prefix-p "" "abc")
 (string-prefix-p "abcd" "abc")
 (string-suffix-p "CD" "abcd" t)
 (string-suffix-p "" "abc")
 (compare-strings "ABC" nil nil "abc" nil nil t)
 (compare-strings "abc" nil nil "abc" nil nil)
 (compare-strings "abd" nil nil "abc" nil nil)
 (compare-strings "xabcy" 1 4 "abc" nil nil)
 (compare-strings "ab" nil nil "abc" nil nil)
 (compare-strings "abc" nil nil "ab" nil nil)
 (compare-strings "" nil nil "" nil nil)
 (compare-strings "ABD" nil nil "abc" nil nil t)
 ;; A batch of small ones, each the same shape: a parameter accepted and
 ;; dropped, or a guard that never fired.  `delete' built a fresh list so it
 ;; removed nothing from the caller's; `nthcdr' walked past a negative N and
 ;; answered nil for every negative index; `make-list' of a negative length
 ;; answered nil rather than signalling; `string-equal' fell through to
 ;; `equal' so (string-equal 5 5) was t; `string-empty-p' called nil empty
 ;; because (length nil) is 0; `copy-sequence' returned a non-sequence
 ;; unchanged, so a caller copying in order to mutate mutated the original;
 ;; and `lsh' did not exist at all.
 (let ((l (list 1 2 3))) (delete 2 l) l)
 (delete 2 (list 1 2 3))
 (delete 1 (list 1 1 2))
 (delete 1 (vector 1 2 1))
 (delete ?a "aba")
 (nth -1 '(1 2 3))
 (nth 1 '(1 2 3))
 (nthcdr -1 '(1 2 3))
 (condition-case e (make-list -1 'a) (error (car e)))
 (make-list 0 'a)
 (make-list 3 'a)
 (condition-case e (string-equal 5 5) (error (car e)))
 (string-equal "a" "a")
 (string-equal 'a "a")
 (string-empty-p nil)
 (string-empty-p "")
 (string-empty-p "x")
 (condition-case e (copy-sequence 5) (error (car e)))
 (copy-sequence (list 1 2))
 (lsh -1 -1)
 (lsh -8 -2)
 (lsh 1 4)
 (lsh 16 -2)
 (alist-get 'a '((a . 1)))
 (alist-get "a" '(("a" . 1)) nil nil #'equal)
 (alist-get 'z '((a . 1)) 'dflt)
 ;; The printer.  `print-length' and `print-level' did not exist, so both
 ;; were ignored -- and they are the only bound on output size, so a
 ;; circular structure printed until something gave out.  Symbol escaping
 ;; was per-character only, so a symbol whose whole NAME reads as a number,
 ;; or as the dot of a dotted pair, printed as that: (intern "12") printed
 ;; 12, which reads back as the integer.  A print-then-read round trip
 ;; silently changed the type, which is what the round-trip cases below are
 ;; really testing.
 ;; P2.0b: the long-string fast path must preserve canonical escapes.
 (let* ((print-escape-newlines t) (print-escape-control-characters nil)
        (print-escape-multibyte t) (print-escape-nonascii t)
        (s (concat (make-string 80 97) "\"\\\n")))
   (list (prin1-to-string s)
         (equal s (car (read-from-string (prin1-to-string s))))))
 (let* ((print-escape-newlines nil) (print-escape-control-characters t)
        (s (concat (make-string 80 97) "\t\r\f")))
   (list (prin1-to-string s)
         (equal s (car (read-from-string (prin1-to-string s))))))
 (let ((print-length 2)) (prin1-to-string '(1 2 3 4)))
 (let ((print-length 2)) (prin1-to-string [1 2 3 4]))
 (let ((print-length 2)) (prin1-to-string '((1 2 3) (4 5 6) (7 8 9))))
 (let ((print-length nil)) (prin1-to-string '(1 2 3)))
 (let ((print-level 2)) (prin1-to-string '(1 (2 (3 (4))))))
 ;; print-level bounds LIST nesting only; a vector prints in full
 (let ((print-level 2)) (prin1-to-string [1 [2 [3 [4]]]]))
 (prin1-to-string (intern "12"))
 (prin1-to-string (intern "."))
 (prin1-to-string (intern ""))
 (prin1-to-string (intern "a b"))
 (prin1-to-string 'abc)
 (let ((s (intern "12"))) (eq (car (read-from-string (prin1-to-string s))) s))
 (let ((s (intern "."))) (eq (car (read-from-string (prin1-to-string s))) s))
 (let ((s (intern "a b"))) (eq (car (read-from-string (prin1-to-string s))) s))
 (type-of (car (read-from-string (prin1-to-string (intern "12")))))
 (equal (car (read-from-string (prin1-to-string "a\"b"))) "a\"b")
 (equal (car (read-from-string (prin1-to-string '(1 "a" b)))) '(1 "a" b))
 ;; An index outside a sequence used to answer nil, which is
 ;; indistinguishable from a slot that genuinely holds nil -- so reading
 ;; past the end was a silent wrong answer and a handler written for
 ;; `args-out-of-range' never fired.  `intern' took a symbol and returned
 ;; it, because the name buffer of a Symbol reads just like a Str's.
 (condition-case e (aref [1 2 3] 5) (error e))
 (condition-case e (aref [1 2 3] -1) (error e))
 (condition-case e (aref "abc" 5) (error e))
 (condition-case e (elt "abc" 5) (error e))
 (condition-case e (elt [1 2 3] 5) (error e))
 (aref [1 2 3] 1)
 (aref "abc" 1)
 (condition-case e (intern 'foo) (error e))
 (intern "nl-diff-interned")
 ;; maphash reaches every entry
 (let ((h (make-hash-table :test 'equal)) (n 0))
   (puthash "b" 2 h) (puthash "a" 1 h) (puthash "c" 3 h)
   (maphash (lambda (_k v) (setq n (+ n v))) h)
   n)
 ;; --- 2026-08-19, found by an Emacs-parity sweep rather than by hand ---
 ;; Each of these answered something Emacs does not, and answered it
 ;; silently: no error, no warning, just a different value.
 (list (car nil) (cdr nil)
       (condition-case e (car 5) (wrong-type-argument (cdr e)))
       (condition-case e (cdr 5) (wrong-type-argument (cdr e))))
 ;; List accessors must reject arity before touching an absent value slot.
 (list (condition-case e (car) (wrong-number-of-arguments e))
       (condition-case e (cdr) (wrong-number-of-arguments e))
       (condition-case e (car nil nil) (wrong-number-of-arguments e))
       (condition-case e (funcall #'cdr nil nil) (wrong-number-of-arguments e))
       ;; Emacs names the subr object for `apply'; this reader names its
       ;; symbol. Compare condition/count without equating representations.
       (condition-case e (apply #'car '(nil nil nil))
         (wrong-number-of-arguments (list (car e) (car (cdr (cdr e)))))))
 (condition-case e (symbol-value 'nelisp-parity-unbound-zz) (error e))
 ;; Special declarations survive a failing initializer independently of the
 ;; global value cell. Dynamic frame visibility is qualified separately.
 (progn
   (condition-case nil (defvar par-special-declaration (error "init")) (error nil))
   (list (special-variable-p 'par-special-declaration)
         (boundp 'par-special-declaration)
         (let ((par-special-declaration nil)) (special-variable-p 'par-special-declaration))
         (boundp 'par-special-declaration)))
 ;; Shared min/max guards reject absent arguments and excess optional slots.
 (list (condition-case e (string-search "a") (wrong-number-of-arguments e))
       (condition-case e (string-search "a" "a" nil nil)
         (wrong-number-of-arguments e)))
 ;; GNU allows a sole spread list, and validates it before function lookup.
 (list (apply '(+ 1 2)) (apply '(list))
       (condition-case e (apply 'list) (wrong-type-argument e))
       (condition-case e (apply nil) (void-function e))
       (condition-case e (apply '(list . 2)) (wrong-type-argument e))
       (condition-case e (apply (cons 'list (vector 1))) (wrong-type-argument e)))
 (let ((cycle (list 'list)))
   (setcdr cycle cycle)
   (condition-case e (apply cycle) (circular-list (car e))))
 ;; Shared fixed-arity guards run before primitive type checks or reads.
 (list (condition-case e (cons) (wrong-number-of-arguments e))
       (condition-case e (eq nil) (wrong-number-of-arguments e))
       (condition-case e (aset nil nil) (wrong-number-of-arguments e))
       (condition-case e (make-vector nil nil nil) (wrong-number-of-arguments e))
       ;; `bignump' is the one row here whose error PAYLOAD is build-variant.
       ;; Two stock Emacs 30.1 builds disagree: this host answers
       ;; `(wrong-number-of-arguments bignump 0)' and CI's purcell-built Emacs
       ;; answers `(wrong-number-of-arguments (1 . 1) 0)'.  Since this gate
       ;; recomputes its reference from whatever Emacs is on the machine, a
       ;; row that captures the whole error object cannot be green on both --
       ;; it failed CI runs 35213336782 through 35277047470 for exactly that.
       ;; The four rows above were measured to agree on every build available
       ;; here, so only this one changes: capture the condition, and keep the
       ;; arity claim through `func-arity', which is a public API and does not
       ;; vary by build (both sides measured `(1 . 1)').
       (condition-case e (bignump) (wrong-number-of-arguments (car e)))
       (func-arity 'bignump))
 (list (zerop 0.0) (zerop -0.0) (zerop 0) (zerop 1.5)
       (condition-case e (zerop "a") (wrong-type-argument (cdr e))))
 (list (round 0.5) (round 1.5) (round 2.5) (round -0.5) (round -1.5)
       (round 2.4) (round 7 2) (round -7 2) (round 5))
 (list (isnan (/ 0.0 0.0)) (isnan 1.0))
 (let ((l (list 1 2 3))) (list (nbutlast l 1) l (nbutlast (list 1 2) 9)))
 (upcase-initials "hello wORLD")
 (list (string-trim-left "xxab" "x+") (string-trim-right "abxx" "x+")
       (string-trim-left "  ab") (string-trim-right "ab  ")
       (string-trim-left "ab" "x+"))
 (list (format-message "`%s'" "q") (format-message "no quotes"))
 (list (intern-soft "zz-never-interned-parity") (intern-soft 'car))
 ;; 2026-09-06: `intern-soft' and the OBARRAY type check of `intern' moved
 ;; into native arms and the prelude stopped defining either, so both
 ;; halves of a run reach the same code.  These pin that the arms answer
 ;; what the wrappers answered, and what Emacs answers.
 (list (condition-case e (intern "nl-diff-ob" 'not-an-obarray) (error e))
       (condition-case e (intern-soft "nl-diff-ob" 'not-an-obarray) (error e))
       (condition-case e (intern-soft 5) (error e))
       (intern-soft "nil") (intern-soft "t") (eq (intern "nil") nil)
       (let ((s (intern "nl-diff-soft-hit"))) (eq (intern-soft "nl-diff-soft-hit") s)))
 ;; `format' takes a native fast path for plain directives with matching
 ;; arguments (`nelisp--format-simple'); the bare native arm and the
 ;; prelude layer over it must agree on exactly those shapes.  No string
 ;; nested in the list: `%s' of a list prints one quoted here and unquoted
 ;; in Emacs, a pre-existing printer gap both paths share.
 (list (format "abc") (format "%s-%d" "nl" 7) (format "%c%%" 97)
       (format "%x %X %o %i" 255 255 8 -3)
       (format "%s|%s|%s|%s" 1.5 'sym '(1 a) nil)
       (format "%s extra" "a" "b"))
 ;; Space replacement contributes encoded bytes to a unibyte regexp.
 (let ((case-fold-search nil))
   (mapcar (lambda (row)
             (let* ((search-spaces-regexp (car row))
                    (hit (string-match (unibyte-string 32) (cadr row))))
               (list hit (and hit (match-data t)))))
           (list (list (string 255) (unibyte-string 195 191))
                 (list (string-to-multibyte (unibyte-string 255))
                       (unibyte-string 193 191)))))
 ;; Repeated groups retain their continuation while trying alternatives.
 (let ((case-fold-search t))
   (mapcar (lambda (row)
             (let ((hit (string-match (car row) (cadr row))))
               (list hit (and hit (match-data t)))))
           '(("\\`a*b\\|c\\'" "aaaac") ("\\`\\(a*\\)a\\'" "aaa")
             ("\\`\\([^k]*\\)k\\'" "Kk") ("\\`\\([A-Z]*\\)b\\'" "Kb"))))
 (let ((case-fold-search t))
   (list (string-match "\\`/[[:alnum:]]*\\'" "/home/user/file.el")
         (string-match "\\`/[[:alnum:]]*\\'" "/HOME")
         (string-match "[A-Z]+" "abc")
         (string-match "[^[:alnum:]]+" "/:")))
 (let ((case-fold-search nil))
   (mapcar (lambda (row)
             (let ((hit (string-match (car row) (cadr row))))
               (list hit (and hit (match-data t)))))
           '(("\\(ab\\|a\\)*b" "ab")
             ("\\(ab\\|a\\)+b" "ab")
             ("\\(ab\\|a\\)?b" "b")
             ("\\(ab\\|a\\)\\{1,2\\}b" "ab")
             ("\\(\\(a\\|b\\)*\\)\\2" "ab")
             ("\\(a\\|b\\)*\\1" "abb")
             ("\\(a?\\|b\\)\\{0,2\\}a" "baa"))))
 ;; The regexp engine: shy groups, explicit numbering, word boundaries,
 ;; non-greedy quantifiers, folding, and \N in a replacement.
 (list (string-match "\\(?:x+\\)" "xxab")
       (string-match "\\`\\(?:x+\\)" "xxab")
       (progn (string-match "\\(?2:x\\)\\(?1:a\\)" "xxab") (match-string 1 "xxab"))
       (progn (string-match "a.*?b" "axbxb") (match-string 0 "axbxb"))
       (string-match "\\ba" " a")
       (let ((case-fold-search t)) (string-match "A" "a"))
       (let ((case-fold-search nil)) (string-match "A" "a"))
       (let ((case-fold-search t)) (string-match "[a-z]" "A"))
       (let ((case-fold-search t)) (string-match "[^a-z]" "A")))
 (list (replace-regexp-in-string "\\(a\\)" "[\\1]" "a")
       (replace-regexp-in-string "a" "[\\&]" "a")
       (replace-regexp-in-string "\\(a\\)" "[\\1]" "a" nil t))
 (list (error-message-string '(error "m"))
       (error-message-string '(wrong-type-argument listp 5))
       (error-message-string '(args-out-of-range "abc" 0 9))
       (error-message-string '(arith-error))
       (error-message-string '(user-error "u")))
 (list (macroexpand-1 '(when t 1)) (macroexpand-1 '(unless t 1)))
 (list (length= (list 1 2) 2) (length< (list 1 2) 3) (length> (list 1 2) 1)
       (file-name-concat "a" "b") (string-distance "ab" "ac")
       (let ((case-fold-search t)) (char-equal ?a ?A)))

 ;; --- 2026-08-19, second parity sweep ---
 (list (condition-case e (error "msg %d" 1) (error e))
       (condition-case e (error "n=%s" 'x) (error (error-message-string e))))
 (list (concat '(97 98)) (concat [97 98]) (concat "a" '(98) [99]) (concat))
 (list (condition-case e (substring "abc" 0 9) (error e))
       (condition-case e (substring "abc" 9) (error e))
       (condition-case e (substring "abc" 2 1) (error e))
       (substring "abc" -2) (substring "abc" 1 nil) (substring "abc" 3)
       (substring "abc" 1 -1) (substring "あいう" 1 2)
       (condition-case e (substring [1 2 3] 0 9) (error e)))
 ;; Case mapping over the ranges the prelude claims: ASCII, Latin-1, Latin
 ;; Extended-A, Greek, Cyrillic.  Outside them a character passes through,
 ;; which is a stated limit -- the CJK case is here to pin that, not to
 ;; claim coverage.
 (list (upcase "aé") (downcase "AÉ") (upcase "αβγ") (downcase "ΑΒΓ")
       (upcase "абв") (downcase "АБВ") (upcase "āăą") (downcase "ĀĂĄ")
       (upcase "ß") (upcase ?ß) (upcase "あい") (capitalize "éa bÉ")
       (upcase-initials "héllo wORLD"))
 (list (string-to-number "1.5") (string-to-number "ff" 16)
       (string-to-number "12abc") (string-to-number "") (string-to-number "-1.5e3")
       (string-to-number "  12") (string-to-number "101" 2) (string-to-number "1e3")
       (string-to-number ".5") (string-to-number "-.5") (string-to-number "+3")
       (string-to-number "1.") (string-to-number "-2.") (string-to-number "0x10"))
 (list (pcase 5 ((or (and (pred integerp) n) n) n))
       (pcase 3 ((or 1 2 n) n))
       (pcase "s" ((or (pred integerp) (pred stringp)) 'ok)))
 ;; Nested `or' patterns with a `pcase--dontcare' fallback are used by
 ;; vendor `macroexp--expand-all' to destructure `let' forms.  Emacs keeps
 ;; the structural bindings and gives the fallback safe nil projections.
 (list (pcase (cons 1 nil)
         (`(,(or `(,a . ,b) pcase--dontcare) . ,_) (list a b)))
       (pcase (cons (cons 1 2) nil)
         (`(,(or `(,a . ,b) pcase--dontcare) . ,_) (list a b))))
 (list (key-description (kbd "C-x")) (key-description (kbd "C-x C-f"))
       (key-description (kbd "M-x")) (key-description (kbd "SPC"))
       (key-description (kbd "a b")))

 ;; `sxhash' values are explicitly unspecified by Emacs, so what is compared
 ;; is the contract -- `equal' objects hash equal, and the answer is an
 ;; integer -- not the numbers.
 (list (= (sxhash-equal (list 1 2)) (sxhash-equal (list 1 2)))
       (= (sxhash-equal "ab") (sxhash-equal "ab"))
       (= (sxhash-equal (vector 1 "a")) (sxhash-equal (vector 1 "a")))
       (integerp (sxhash 5)) (integerp (sxhash-eq 'a)) (integerp (sxhash-eql 1.5)))

 ;; `condition-case' :success -- the clause was inert, so the protected form's
 ;; value came back instead of the handler's, which is exactly what a
 ;; `condition-case' with no handler answers.
 (list (condition-case e 5 (:success (list 'ok e)))
       (condition-case nil 5 (:success 'ran))
       (condition-case e 5 (error 'err) (:success (list 'ok e)))
       (condition-case e 5 (:success (list 'ok e)) (error 'err))
       (condition-case e (error "x") (error 'err) (:success 'ok))
       (condition-case e 5 (:success 1 2 (list 'v e)))
       (condition-case a (condition-case b 7 (:success (* b 2))) (:success (+ a 1)))
       (let ((e 99)) (list (condition-case e 5 (:success e)) e)))

 ;; `regexp-opt' is Emacs's algorithm now, so the generated TEXT is compared,
 ;; not just what it matches.
 (list (regexp-opt '("ab" "ac")) (regexp-opt '("abc")) (regexp-opt '())
       (regexp-opt '("a" "b" "c")) (regexp-opt '("a" "b" "c" "d" "e" "f"))
       (regexp-opt '("a" "bc" "b" "cd")) (regexp-opt '("axz" "byz"))
       (regexp-opt '("" "a" "ab")) (regexp-opt '("ab" "ac") t)
       (regexp-opt '("ab" "ac") "\\(?1:") (regexp-opt '("if" "then" "else") 'words)
       (regexp-opt '("car" "cdr") 'symbols)
       (regexp-opt '("defun" "defvar" "defmacro" "defconst"))
       (regexp-opt '("a." "a*" "a+")) (regexp-opt '("]" "^" "-" "a"))
       (regexp-opt '("ad" "d")) (regexp-opt '("alpha" "alpine" "alps" "beta" "betamax"))
       (regexp-opt '("0" "1" "2" "3" "7" "8" "9")))
 ;; Word and symbol edges, and syntax classes: `_' is a symbol constituent,
 ;; not a word one, which moves every \b boundary that touches it.
 (list (string-match "\\bx" "_x") (string-match "\\bx" " x") (string-match "\\bx" "ax")
       (string-match "\\w" "_") (string-match "\\w" "a")
       (string-match "\\<x" "_x") (string-match "\\<x" " x") (string-match "\\<x" "ax")
       (string-match "x\\>" "x ") (string-match "x\\>" "xa") (string-match "x\\>" "x_")
       (string-match "\\_<x" "_x") (string-match "\\_<x" " x")
       (string-match "x\\_>" "x_") (string-match "x\\_>" "x ")
       (string-match "\\Sw" "a") (string-match "\\W" "a") (string-match "\\W" " ")
       (string-match (regexp-opt '("if" "then") 'words) "x then y"))

 ;; Arguments that were accepted and ignored -- the shape `make
 ;; partial-inventory' now enumerates.
 (list (string-trim "xxaxx" "x+" "x+") (string-trim "xxa" "x+") (string-trim "  a  ")
       (seq-mapcat #'list '(1 2) 'vector) (seq-mapcat #'list '(1 2))
       (split-string "a,,b" "," t) (split-string " a , b " "," nil " +"))

 ;; Calling a non-function ENDED THE PROCESS -- uncatchable, so nothing
 ;; downstream could defend against it.  Found by `make parity-fuzz'.
 (list (condition-case e (funcall "abc" 1) (error e))
       (condition-case e (funcall 1 1) (error e))
       (condition-case e (mapcar "abc" (list 1)) (error e))
       (condition-case e (apply "abc" (list 1)) (error e))
       (condition-case e (funcall 'no-such-fn-zz 1) (error e))
       (funcall 'car (list 1 2))
       (funcall (lambda (x) (* x 2)) 21))

 ;; Arithmetic read a non-number through the value word of its Sexp and
 ;; answered with whatever sat there: (* "" 0) was 0.  Every operator now
 ;; names `number-or-marker-p', as Emacs does.
 (list (condition-case e (* "" 0) (error e))
       (condition-case e (+ 1 "a") (error e))
       (condition-case e (- nil 1) (error e))
       (condition-case e (/ "a" 2) (error e))
       (condition-case e (/= 0 "a") (error e))
       (condition-case e (= 1 "a") (error e))
       (condition-case e (< 1 'x) (error e))
       (condition-case e (1+ "a") (error e))
       (condition-case e (mod "a" 2) (error e)))
 (list (+ 1 2 3) (+) (- 10 3) (- 5) (* 2 3 4) (*) (/ 7 2) (/ 7.0 2)
       (mod -7 2) (% -7 2) (1+ 5) (1- 5) (1+ 1.5) (= 1 1.0) (< 1 2 3)
       (>= 3 2) (/= 1 2) (+ 1 2.5) (* 2 1.5))

 ;; String functions signalled `sequencep' where Emacs signals `stringp',
 ;; because the first thing they touch is `length'.  A handler written for
 ;; the documented condition never fired.
 (list (condition-case e (string-replace "a" '(1) ["b"]) (error e))
       (string-replace "a" "b" "aaa")
       (condition-case e (base64-decode-string 0 "x" "y") (error e))
       (base64-decode-string "YWJj")
       (condition-case e (read-from-string "") (error (car e)))
       (condition-case e (read-from-string "  ") (error (car e)))
       (read-from-string "(1 2)") (read-from-string "nil") (read-from-string "xx(1)" 2)
       (list (sequencep 0) (sequencep "a") (sequencep '(1)) (sequencep [1]) (sequencep nil))
       (seq-reverse "ab") (seq-reverse '(1 2)) (seq-reverse [1 2])
       (last t) (last '(1 2 3)) (last '(1 2 3) 2) (last nil)
       (condition-case e (capitalize nil) (error e)) (capitalize "ab cd")
       (condition-case e (mapcan #'list :key) (error e)) (mapcan #'list '(1 2)))

 ;; Predicate names, from `make parity-fuzz': each of these answered rather
 ;; than signalling, or signalled a predicate a handler would not match.
 (list (condition-case e (elt 0 '(1 2)) (error e))
       (condition-case e (elt 'foo 0) (error e))
       (elt '(1 2 3) 1) (elt [1 2 3] 2) (elt "abc" 1) (elt nil 0)
       (condition-case e (concat t) (error e))
       (condition-case e (concat 'foo) (error e))
       (concat "a" '(98) [99]) (concat nil) (concat)
       (condition-case e (hash-table-count 0) (error e))
       (hash-table-count (make-hash-table))
       (condition-case e (string-as-multibyte 0) (error e))
       (string-as-multibyte "ab")
       (condition-case e (string-make-unibyte 0) (error e))
       (condition-case e (nthcdr "" '(1)) (error e))
       (condition-case e (nth "" '(1)) (error e))
       (nthcdr 1 '(1 2 3)) (nth 1 '(1 2 3)) (nthcdr -1 '(1 2)))

 ;; `symbolp' checks.  `get' and `boundp' answered nil, which is also the
 ;; answer for a symbol that simply has no such property or binding, and
 ;; `fmakunbound'/`defalias'/`fset' answered their argument.
 (list (condition-case e (fmakunbound "ABC") (error e))
       (condition-case e (get -7 'k) (error e))
       (condition-case e (put 1 'k 'v) (error e))
       (condition-case e (set "s" 1) (error e))
       (condition-case e (boundp 1) (error e))
       (condition-case e (defalias 100 'car) (error e))
       (condition-case e (fset 100 'car) (error e))
       (condition-case e (format 65) (error e))
       (condition-case e (file-name-directory 0) (error e))
       (condition-case e (string-trim-right nil) (error e))
       (condition-case e (string-trim-left nil) (error e)))
 (list (progn (put 'zzq 'k 'v) (get 'zzq 'k)) (get 'zzq-none 'k) (boundp 'features)
       (progn (set 'zzv 7) (symbol-value 'zzv)) (format "%s-%d" "a" 3)
       (file-name-directory "/a/b") (file-name-directory "b")
       (string-trim-right "ab  ") (string-trim-left "  ab")
       ;; `fmakunbound' unbinds by fsetting nil, and a nil function cell is
       ;; NOT fbound -- reporting t made it look like it had done nothing.
       (progn (defun zzf () 1) (fmakunbound 'zzf) (fboundp 'zzf))
       (let ((s 'zz-alias-a)) (defalias s 'car) (list (fboundp 'zz-alias-a) (fboundp 's)))
       (progn (defalias 'zz-alias-d (lambda (x) (* x 3))) (zz-alias-d 5)))

 ;; `plistp', `obarrayp', and a `locate-file' that was simply absent.
 ;; `plist-get' is deliberately the lenient one -- Emacs answers nil there
 ;; and signals for the other two.
 (list (condition-case e (plist-member "s" 'k) (error e))
       (plist-get "s" 'k)
       (condition-case e (plist-put "s" 'k 1) (error e))
       (plist-member '(:a 1 :b 2) :b) (plist-get '(:a 1) :a) (plist-get '(:a 1) :z)
       (plist-put (list :a 1) :b 2) (plist-get nil :a)
       (condition-case e (special-variable-p "s") (error e))
       (condition-case e (intern-soft "x" 65) (error e))
       (intern-soft "car") (intern-soft "zz-never-zz")
       (list (obarrayp 1) (obarrayp [1 2]))
       (condition-case e (locate-file 7 [] 1) (error e))
       (condition-case e (locate-file nil '("a")) (error e))
       (locate-file "zz-no-such-file" '("/tmp")))

 ;; Index arguments name `integerp', and the stubs for subsystems this
 ;; runtime does not have (timers, processes, coding systems) reject a
 ;; wrong-typed argument rather than answering as if they had worked.
 (list (condition-case e (read-from-string "abc" "x") (error e))
       (condition-case e (read-from-string "abc" 0 "x") (error e))
       (read-from-string "(1)") (read-from-string "xx(1)" 2)
       (condition-case e (memq 1 -1.5) (error e))
       (memq 2 '(1 2 3)) (memq 9 '(1 2)) (memq 1 nil)
       (condition-case e (encode-coding-string "a" 12354) (error e))
       (condition-case e (decode-coding-string "a" 12354) (error e))
       (encode-coding-string "ab" 'utf-8) (decode-coding-string "ab" 'utf-8)
       (condition-case e (copy-hash-table "x") (error e))
       (let ((h (make-hash-table))) (puthash 1 2 h) (gethash 1 (copy-hash-table h)))
       (condition-case e (cancel-timer "x") (error e))
       (condition-case e (process-put "x" 'k 1) (error e)))

 ;; One helper per PREDICATE, not one per function: Emacs names a specific
 ;; predicate for each requirement and a handler matches on that name, so
 ;; getting the name wrong is the same failure as not checking at all.
 (list (condition-case e (ash "" 3) (error e)) (ash 8 -1)
       (condition-case e (logand "x" 1) (error e)) (logand 12 10)
       (condition-case e (logior '("a") 1) (error e)) (logior 12 10)
       (condition-case e (string-to-char 65) (error e)) (string-to-char "abc")
       (condition-case e (char-to-string '(1 2)) (error e)) (char-to-string 97)
       (condition-case e (gethash 1 'foo) (error e))
       (condition-case e (string-empty-p 12354) (error e)) (string-empty-p "")
       (condition-case e (int-to-string '((a . 1))) (error e)) (int-to-string 42)
       (condition-case e (string nil) (error e)) (string 97 98)
       (condition-case e (fceiling ["a"]) (error e)) (fceiling 1.2)
       (condition-case e (file-name-absolute-p -1) (error e)) (file-name-absolute-p "/a")
       (condition-case e (string-pad "ab" -1.5) (error e)) (string-pad "ab" 4)
       (condition-case e (add-to-list 1 'x) (error e))
       (condition-case e (frame-height -1.5) (error e))
       (condition-case e (generate-new-buffer ["a"]) (error e))
       (condition-case e (set-file-modes "/tmp/x" '(1)) (error e))
       (condition-case e (rename-file '(1 2) "b") (error e))
       (condition-case e (seq-do #'identity 3) (error e)) (seq-do #'identity '(1 2))
       (condition-case e (seq-position 2 1) (error e)) (seq-position '(1 2 3) 2))

 ;; (symbol-name nil) answered "" -- nil and t are their own tags here, not
 ;; Symbols, so the name pointer and length are both zero.  It reaches
 ;; further than it looks: `string-equal' compares a symbol BY ITS NAME, so
 ;; (string= nil "") was t here and nil in Emacs, and `string-empty-p'
 ;; inherited that.
 (list (symbol-name nil) (symbol-name t) (symbol-name 'foo) (length (symbol-name nil))
       (string-equal nil "") (string-equal nil "nil") (string-equal 'foo "foo")
       (condition-case e (string-empty-p nil) (error e))
       (condition-case e (string-empty-p 12354) (error e))
       (string-empty-p "") (string-empty-p 'foo))

 ;; NOTE: `cl-defstruct' with a leading docstring is NOT a case here.  It was
 ;; taken for a slot name until today, and it only worked because
 ;; `symbol-name' answered for a string -- the moment that signalled
 ;; `symbolp', every `cl-defstruct' with a docstring stopped compiling, which
 ;; is how it was found.  It cannot be compared here because `cl-defstruct'
 ;; does not exist in `emacs -Q'; `standalone-reader-test' covers it instead.

 ;; More predicate names.  `%' is INTEGER remainder, so it names
 ;; `integer-or-marker-p' where the general arithmetic ops name
 ;; `number-or-marker-p' -- a float is rejected there and accepted by `mod'.
 (list (condition-case e (base64-encode-string 1) (error e)) (base64-encode-string "abc")
       (condition-case e (directory-file-name 1) (error e)) (directory-file-name "/a/b/")
       (condition-case e (file-name-as-directory 1) (error e)) (file-name-as-directory "a")
       (condition-case e (file-name-nondirectory 1) (error e)) (file-name-nondirectory "/a/b")
       (condition-case e (file-name-sans-extension 1) (error e)) (file-name-sans-extension "a.b")
       (condition-case e (regexp-quote 1) (error e)) (regexp-quote "a.b")
       (condition-case e (format-message 1) (error e)) (format-message "`a'")
       (condition-case e (string-blank-p 1) (error e)) (string-blank-p "  ")
       (condition-case e (assoc 1 "s") (error e)) (assoc 'a '((a . 1)))
       (condition-case e (member 1 "s") (error e)) (member 2 '(1 2))
       (condition-case e (expt "a" 2) (error e)) (expt 2 10)
       (condition-case e (floor '(1 2 3)) (error e)) (floor 1.7)
       (condition-case e (truncate t) (error e)) (truncate -1.5)
       (condition-case e (mod :key 2) (error e)) (mod -7 2)
       (condition-case e (% "a" 2) (error e)) (% -7 2)
       (condition-case e (round "a") (error e)) (round 2.5))

 ;; `process-status' is the lenient one -- Emacs accepts a buffer or a
 ;; process NAME, so "not a process object" is nil there, not an error.
 ;; `process-put' next to it signals.  Two contracts, not one.
 (list (condition-case e (seq-elt 3 0) (error e)) (seq-elt '(1 2 3) 1)
       (process-status "x")
       (condition-case e (mapcar #'identity 3) (error e)) (mapcar #'1+ '(1 2))
       (condition-case e (regexp-opt "s") (error e)) (regexp-opt '("ab" "ac"))
       (condition-case e (file-truename 1) (error e))
       (condition-case e (buffer-file-name "a") (error e)) (buffer-file-name)
       (condition-case e (make-bool-vector [1] t) (error e))
       (condition-case e (log "a") (error e))
       (< (abs (- (log 2.718281828459045) 1.0)) 1e-12)
       (< (abs (- (log 8 2) 3.0)) 1e-12)
       (condition-case e (generate-new-buffer ["a"]) (error e)))

 ;; `remove' is type-preserving: answering a list of character codes for a
 ;; string is a different TYPE flowing into whatever the caller does next.
 ;; `string-lessp' takes a string OR a symbol, like `string='.
 (list (condition-case e (string-lessp 1 "a") (error e))
       (string-lessp 'a "b") (string-lessp "a" "b")
       (condition-case e (string-greaterp 1 "a") (error e)) (string-greaterp "b" "a")
       path-separator
       (remove ?a "abc") (remove 2 [1 2 3]) (remove 2 '(1 2 3)) (remove 9 '(1 2))
       (help-add-fundoc-usage "Doc." '(a b)) (help-add-fundoc-usage nil '(x)))

 ;; `fboundp' answered t for a name that has only a VARIABLE binding: the
 ;; mirror keeps a function-cell entry holding an unbound sentinel.  Anything
 ;; that probes before calling -- most defensive elisp -- then called
 ;; something that was never a function.
 (list (progn (defconst zz-par-dual "V") (defun zz-par-dual () "F")
              (list zz-par-dual (fboundp 'zz-par-dual) (zz-par-dual)))
       (progn (defconst zz-par-var "V2") (fboundp 'zz-par-var))
       (condition-case e (funcall nil) (error e))
       (condition-case e (funcall 'nosuch-zz-fn) (error e))
       (prin1-to-string nil 7) (prin1-to-string "a\"b") (prin1-to-string "ab" t)
       (terpri nil nil) (terpri)
       (condition-case e (memql -1 '(1 2 . 3)) (error e))
       (memql 2 '(1 2 3)) (memql 9 '(1 2))
       (condition-case e (memql 1 "s") (error e))
       (path-separator) path-separator)

 ;; Index arguments name `fixnump'/`integerp'; a STREAM that is not a
 ;; function is an error rather than being ignored -- output was going
 ;; somewhere the caller did not ask for and nothing said so.
 (list (condition-case e (elt "abc" '(1 2)) (error e)) (elt "abc" 1)
       (condition-case e (substring "abc" t) (error e)) (substring "abc" 1)
       (condition-case e (unibyte-string nil) (error e)) (unibyte-string 97 98)
       (condition-case e (symbol-value 2) (error e))
       (condition-case e (set-file-modes '(1 2) '(1)) (error e))
       (help-split-fundoc "abc" 'foo) (help-split-fundoc nil 'foo)
       (bool-vector-p :key) (point-min) (locate-library "zz-no-such-lib-zz")
       (condition-case e (seq-position '(1 . 2) 48) (error e)) (seq-position '(1 2 3) 2)
       (condition-case e (char-uppercase-p "a") (error e))
       (char-uppercase-p ?A) (char-uppercase-p ?a)
       (string-version-lessp nil "x") (string-version-lessp "a1" "a2")
       (set-buffer-multibyte "abc") (set-buffer-multibyte nil)
       (define-error 'zz-par-err "msg")
       (condition-case e (princ 97 "s") (error e))
       (condition-case e (prin1 1.5 -7) (error e))
       (condition-case e (print 32 0) (error e))
       (condition-case e (write-char 65 :key) (error e)))

 ;; The bitwise predicate is POSITION-dependent, not type-dependent:
 ;; (logand "x" 1) names `integer-or-marker-p' and (logior 1 "s") names
 ;; `number-or-marker-p'.  Reasoning from "which check fails first" gets
 ;; argument one wrong; only running it says so.
 (list (> '((a . 1))) (condition-case e (min '(1 2) '(1)) (error e))
       (last ["a"] -1) (condition-case e (plist-put -1 ["a"] "e") (error e))
       (kill-buffer) (assoc-string 0 0.0 65)
       (string-version-lessp nil "x")
       (condition-case e (string-split '(1 . 2) -1 :key) (error e))
       (condition-case e (regexp-opt 32) (error e))
       (condition-case e (mod :key 0) (error e))
       (condition-case e (mod 5 0) (error e)) (mod -7 2)
       (condition-case e (logior 12354 '("a")) (error e))
       (condition-case e (logand "x" 1) (error e))
       (condition-case e (logior 1 1.5) (error e))
       (condition-case e (% "a" 2) (error e))
       (locate-file "" '(1 2 3) "x")
       (condition-case e (char-to-string -1) (error e)) (char-to-string 97)
       (condition-case e (intern "x" 1) (error e)))

 ;; An improper list: `rassq' names the whole ARGUMENT and the seq- walkers
 ;; name the TAIL they hit.  Measured -- they genuinely differ, and one rule
 ;; for both would be wrong for one of them.
 (list (condition-case e (process-status -1) (error e)) (process-status "x")
       (condition-case e (json-serialize "s" "k") (error e)) (json-serialize "s")
       ;; `byte-compile-file' is NOT compared: src/nelisp-bytecode.el has a
       ;; real one that the standalone does not load, and a prelude stub
       ;; that answers nil would shadow it on the host.  Leaving it
       ;; void-function in the standalone is the honest state.
       (condition-case e (string-version-lessp 48 97) (error e))
       (string-version-lessp "a1" "a2")
       (condition-case e (plist-put -1 ["a"] "e") (error e))
       (plist-put (list :a 1 :b 2) :b 3)
       (condition-case e (rassq ["a"] '(1 . 2)) (error e)) (rassq 1 '((a . 1)))
       (condition-case e (seq-do #'identity '(1 2 . 3)) (error e))
       (seq-do #'identity '(1 2))
       (condition-case e (seq-position '(1 . 2) 48) (error e))
       (condition-case e (seq-reverse [] 1) (error (car e)))
       (condition-case e (seq-empty-p '(1 . 2) -1) (error (car e)))
       (condition-case e (file-truename nil 'x 0.0) (error e))
       (condition-case e (generate-new-buffer ["a"] nil) (error e)))

 ;; `(and (vectorp X) (eq (aref X 0) 'tag))' is unsafe for an EMPTY vector:
 ;; `aref' signals args-out-of-range, so six predicates written that way
 ;; reported a range error where they should have answered nil.
 (list (processp []) (process-live-p '(1 2 . 3))
       (condition-case e (process-status []) (error e))
       (condition-case e (maphash #'ignore 'x) (error e))
       (condition-case e (file-executable-p nil) (error e))
       (condition-case e (file-writable-p ["a"]) (error e))
       (condition-case e (make-list "x" []) (error e)) (make-list 2 'a)
       (condition-case e (make-string 3 -1) (error e)) (make-string 2 ?a)
       (condition-case e (exp '("a")) (error e))
       (< (abs (- (exp 1.0) 2.718281828459045)) 1e-12) (exp 0)
       (condition-case e (lsh 48 "a") (error e)) (lsh 8 -1)
       (condition-case e (symbol-plist "x") (error e))
       (condition-case e (setplist "a" 7) (error e))
       (condition-case e (make-temp-name nil) (error e))
       (functionp t) (functionp nil) (functionp 'car)
       (condition-case e (mapc #'identity 0) (error e)) (mapc #'identity '(1 2))
       (condition-case e (string-pad nil '(1 . 2)) (error e)))

 ;; `string-version-lessp' is NOT `string-lessp': digit runs compare as
 ;; NUMBERS, and the character order is `.' `~' 0-9 A-Z a-z then everything
 ;; else -- so an alphanumeric sorts below a control character.  Derived by
 ;; sorting 1..127 with Emacs and reading the order off; delegating to
 ;; `string-lessp' was wrong for every pair this function exists for.
 (list (string-version-lessp nil "\t x") (string-version-lessp "a2" "a10")
       (string-version-lessp "a10" "a2") (string-version-lessp "a1b2" "a1b10")
       (string-version-lessp "n" "\t") (string-version-lessp "A" "a")
       (condition-case e (split-string 'x 1 "") (error e)) (split-string "a,b" ",")
       (condition-case e (file-truename "a" "b" nil) (error e))
       (condition-case e (run-at-time "ABC" [] []) (error e))
       (condition-case e (decode-char "x" t) (error e))
       (condition-case e (make-symbolic-link "a" '("b") -7) (error e))
       ;; `insert-file-contents-literally' is NOT compared: in `emacs -Q'
       ;; it reaches `buffer-read-only' before the file check, so the two
       ;; disagree about which error comes first for reasons that have
       ;; nothing to do with the file.
       )

 ;; Regex compilation and subgroup validation preserve complete conditions.
 (list (condition-case e (string-match "[" "a") (error e))
       (condition-case e (string-match "\\(" "a") (error e))
       (condition-case e (string-match "" "abc" -5) (error e))
       (progn (string-match "x" "x")
              (condition-case e (match-beginning -1) (error e))))

 ;; The `f' rounding family requires a FLOAT: (ffloor 65) signals while
 ;; (floor 65) is 65.  Accepting any number, which an earlier pass did,
 ;; is the loose reading of a strict contract.
 (list (condition-case e (ffloor 65) (error e)) (ffloor 1.7)
       (condition-case e (fceiling 65) (error e))
       (condition-case e (fround 65) (error e))
       (condition-case e (ftruncate 65) (error e))
       (condition-case e (number-to-string 'x) (error e)) (number-to-string 42)
       (condition-case e (hash-table-test 2) (error e))
       (hash-table-test (make-hash-table :test 'equal))
       (condition-case e (remq ["a"] 'foo) (error e)) (remq 2 '(1 2 3))
       (condition-case e (featurep "a" '(1 2 . 3)) (error e))
       (featurep 'zz-no-feature)
       (condition-case e (logxor "x") (error e)) (logxor 12 10))

 ;; A STREAM that is not a function is an error for `read' and `terpri' too;
 ;; an unknown coding system is `coding-system-error', not a generic one.
 (list (condition-case e (read '((a . 1))) (error e)) (read "(1 2)")
       ;; `terpri' with ENSURE is NOT a case here: ENSURE means "only if not
       ;; already at column 0", so whether the STREAM is reached at all
       ;; depends on what was printed before it.  Emacs answers nil inside
       ;; this file and `invalid-function' on its own, for that reason.  The
       ;; one-argument form below is deterministic.
       (condition-case e (terpri '(1 . 2)) (error e))
       (condition-case e (run-at-time '(1) 48 :key) (error e))
       (condition-case e (decode-coding-string "ABC" t "x") (error e))
       (encode-coding-string "ABC" 'latin-1) (decode-coding-string "ab" 'utf-8)
       (condition-case e (buffer-substring-no-properties '(1 2 3) "x") (error e))
       (condition-case e (plist-put -1 ["a" "b"] "e") (error e))
       (condition-case e (lsh [] 97) (error e)) (condition-case e (lsh 1 1.5) (error e)))

 ;; `featurep' takes nil and t -- they ARE symbols, and rejecting them made
 ;; a feature probe signal.  `file-missing' reports the ABSOLUTE name; a
 ;; relative one leaves the reader guessing which directory the call was in.
 (list (condition-case e (featurep t 1) (error e)) (featurep 'zz-no-feature)
       ;; `insert-file-contents-literally' is NOT a case: in `emacs -Q' the
       ;; scratch buffer is read-only, so Emacs raises `buffer-read-only'
       ;; before it looks at the file.  The two disagree about which error
       ;; comes first for a reason that has nothing to do with the file, and
       ;; the file-missing data itself is checked by hand above.
       )

 ;; `upcase'/`downcase'/`capitalize' take a CHARACTER or a string, so a
 ;; float or a negative is neither -- answering the argument hid that.
 (list (condition-case e (abs nil) (error e)) (abs -3)
       (condition-case e (float [1 2 3]) (error e)) (float 3)
       (condition-case e (frame-width 0.0) (error e))
       (condition-case e (char-equal 7 "e") (error e)) (char-equal ?a ?a)
       (condition-case e (assq-delete-all t "ab") (error e))
       (condition-case e (rassoc ["a"] "x") (error e)) (rassoc 1 '((a . 1)))
       (condition-case e (assq 32 [1 2 3]) (error e)) (assq 'a '((a . 1)))
       (condition-case e (process-get nil 1) (error e))
       (condition-case e (take "ABC" "x") (error e)) (take 2 '(1 2 3))
       (condition-case e (butlast 97 '(1 2 . 3)) (error e)) (butlast '(1 2 3))
       (condition-case e (make-temp-file 'foo) (error e))
       (condition-case e (capitalize -1) (error e))
       (condition-case e (downcase 1.5) (error e))
       (condition-case e (upcase 1.5) (error e)))

 ;; `string-trim-left' and `-right' disagree about which predicate a bad
 ;; REGEXP names -- LEFT walks it and reports the cdr as `listp', RIGHT
 ;; reports the regexp itself as `sequencep'.  One rule for both is wrong
 ;; for one of them.
 (list (condition-case e (error-message-string 1.5) (error e))
       (error-message-string '(error "m"))
       (condition-case e (macroexp--fgrep "x" :key) (error e))
       (condition-case e (fmakunbound nil) (error e))
       (condition-case e (fmakunbound t) (error e))
       (prefix-numeric-value "e") (prefix-numeric-value 3) (prefix-numeric-value '(4))
       (equal-including-properties 32 -1.5) (equal-including-properties "a" "a")
       (condition-case e (string-equal-ignore-case "e" '(1 2 . 3)) (error e))
       (string-equal-ignore-case "AB" "ab")
       (condition-case e (seq-into '(1 2 . 3) -7) (error e)) (seq-into '(1 2) 'vector)
       (condition-case e (seq-concatenate "x") (error e))
       (condition-case e (string-trim-left '(1 2 3) '(1 . 2)) (error e))
       (condition-case e (string-trim-right 7 2) (error e)))

 ;; Arithmetic that walked off the end of its own argument list.  (/ 7) is
 ;; the RECIPROCAL, and reading a second argument that was not there
 ;; segfaulted -- an abort no `condition-case' could see, from a call Emacs
 ;; answers.  `/' also folds over EVERY divisor, and integer division by
 ;; zero traps in hardware unless it is checked first.
 (list (/ 7) (/ 2.0) (/ 100 5 2) (/ 100.0 5 2) (/ 1.0 0)
       (condition-case e (/ 1 0) (error e))
       (condition-case e (% 1 0) (error e))
       (condition-case e (mod 1 0) (error e))
       (symbol-value nil) (symbol-value t)
       (condition-case e (lognot "x") (error e))
       (condition-case e (logand nil 0.0) (error e))
       (condition-case e (logand 1 nil) (error e))
       (condition-case e (logand "x" 1) (error e))
       (condition-case e (ash 97 0.0) (error e)))

 ;; Predicate selection measured one function at a time: `sequencep' for a
 ;; non-sequence, `listp' for the tail an improper list stops on, and
 ;; `integerp' vs `fixnump' by what the sequence turned out to be.
 (list (condition-case e (string< t ["a"]) (error e))
       (condition-case e (string< 1 "a") (error e))
       (string< 'abc "abd") (string> "b" "a")
       (condition-case e (seq-elt "ab" t) (error e))
       (condition-case e (seq-elt '("a") 1.5) (error e))
       (condition-case e (seq-elt '(1 2 . 3) 5) (error e))
       (condition-case e (seq-count 'identity '(1 2 . 3)) (error e))
       (condition-case e (seq-map 'identity '(1 . 2)) (error e))
       (condition-case e (seq-map 'identity 1) (error e))
       (condition-case e (elt '(1 2) 1.5) (error e))
       (condition-case e (elt [1 2] 1.5) (error e))
       (condition-case e (memq 9 '(1 2 . 3)) (error e))
       (condition-case e (assoc "" '(1 . 2)) (error e))
       (condition-case e (nth 7 '(1 . 2)) (error e))
       (condition-case e (nthcdr 5 '(1 2 . 3)) (error e))
       (nthcdr 1 '(1 . 2)) (nthcdr 3 '(1 2 3 . 4)))

 ;; `seq-take'/`seq-drop' preserve the sequence type, check N before SEQ,
 ;; and carry the arity of the generic they are.
 (list (seq-take "abcd" 2) (seq-take [1 2 3] 2) (seq-take '(1 2 3) 2)
       (seq-take "a" -1) (seq-drop "abcd" 2) (seq-drop [1 2 3] 1)
       (seq-drop "abc" -1) (seq-subseq "abcd" 1 3) (seq-subseq [1 2 3] 1)
       (condition-case e (seq-take 12354 '(1 2 3)) (error e))
       (condition-case e (seq-take 12354 5) (error e))
       (condition-case e (seq-take "ab" 1.5) (error e))
       (condition-case e (seq-take 48) (error e))
       (condition-case e (seq-drop 12354) (error e))
       (condition-case e (seq-reverse 'foo -7) (error e))
       (condition-case e (seq-subseq 5 1) (error e)))

 ;; The rest of one afternoon's measurements: each of these answered
 ;; something plausible before.
 (list (condition-case e (make-hash-table nil '(1 2 . 3)) (error e))
       (condition-case e (make-hash-table :bogus 1) (error e))
       (condition-case e (make-hash-table :size) (error e))
       (condition-case e (make-hash-table :test 'nosuch) (error e))
       (condition-case e (defalias :key 'no-such-target-fn) (error e))
       (condition-case e (write-char '(1 2 . 3) t) (error e))
       (condition-case e (substring '(1) 32 'foo) (error e))
       (condition-case e (string-match-p "x" "a" 1.5) (error e))
       (condition-case e (macroexpand-all '(1 2 . 3) 32) (error e))
       (macroexpand-all 48 -1.5)
       (condition-case e (make-string "x" 65) (error e))
       (condition-case e (make-string 2 "x") (error e))
       (condition-case e (set t '(1)) (error e))
       (condition-case e (set :k 1) (error e))
       (max-char 97) (max-char) (frame-height) (frame-width)
       (multibyte-string-p "abc") (multibyte-string-p "\303\251")
       (condition-case e (concat "x" '(1 . 2)) (error e))
       (condition-case e (string-trim-left "abc" '(1 . 2)) (error e))
       (plist-member '(1 2 3) 97) (plist-member '(1 2 3) 3)
       (condition-case e (plist-member '(1 2 . 3) 97) (error e))
       (condition-case e (plist-member '(1 . 2) 97) (error e))
       (condition-case e (file-attribute-size '(1 . 2)) (error e))
       (condition-case e (byte-compile-file 7 "x") (error e))
       (condition-case e (byte-compile-file 'foo) (error e))
       (condition-case e (string-replace "" "a" "b") (error e))
       (sqrt 4) (sqrt 0)
       (funcall (apply-partially '+ 1 2) 3)
       (replace-regexp-in-string "a" "b" "xax")
       (replace-regexp-in-string nil "b" "")
       (replace-regexp-in-string "\\([a-z]\\)" "<\\1>" "ab")
       (replace-regexp-in-string "b" "\\&\\&" "abc")
       (replace-regexp-in-string "b" "z" "abc" nil t)
       (condition-case e (replace-regexp-in-string 0 t "ab") (error e)))

 ;; Objects that print as themselves.  A buffer came out as its backing
 ;; vector, a hash table as 2048 nils, and a closure as the list it is made
 ;; of -- each of them readable Lisp that means something else.  The last one
 ;; could not be printed at all: the printer's fallback formatted the object
 ;; with %S, which re-entered the printer on the same object.
 (list (make-hash-table) (make-hash-table :test 'equal)
       (hash-table-p '(1)) (hash-table-p (make-hash-table))
       (condition-case e (gethash 1 '(1 2 3)) (error e))
       (condition-case e (hash-table-test '(1)) (error e))
       (let ((h (make-hash-table))) (puthash 1 2 h) (list (gethash 1 h) (hash-table-count h)))
       (generate-new-buffer "x") (generate-new-buffer " a b ")
       ;; Forced lexical: this file is loaded with the default binding mode,
       ;; and a DYNAMIC closure captures nothing -- so the env would be nil
       ;; on the host and the case would say nothing about printing one.
       (eval '(let ((a 1)) (lambda () a)) t)
       (eval '(let ((a (list 1))) (lambda () a)) t))

 ;; Numerics that were close but not equal.  A float literal with more than
 ;; eighteen digits OVERFLOWED the reader's mantissa and came back about ten
 ;; times too small; sqrt and exp were each one ULP out.
 (list 1.44269504088896338700e+00 6.93147180369123816490e-01
       1.90821492927058770002e-10 1.66666666666666019037e-01
       (sqrt 2) (sqrt 32) (sqrt 4) (sqrt 123456.789) (sqrt 1e10)
       (exp -1.5) (exp 0) (exp -0.1)
       (condition-case e (sqrt t) (error e))
       (condition-case e (unibyte-string 300) (error e))
       (condition-case e (ash 97 0.0) (error e)))

 ;; One more afternoon of measurements, each one its own rule.
 (list (condition-case e (seq-partition '(1 2 3) 0) (error e))
       (seq-partition '(1 2 3) 2)
       (condition-case e (string-chop-newline -7) (error e))
       (condition-case e (string-chop-newline ["a" "b"]) (error e))
       (macroexpand-all '(1 2 . 3))
       (condition-case e (macroexpand-all '(1 2 . 3) 32) (error e))
       (macroexpand "aXbXc" "x") (macroexpand-1 0.0 -1)
       (condition-case e (number-sequence nil [1 2 3] "") (error e))
       (condition-case e (seq-mapn 1.5 '(1 . 2)) (error e))
       (condition-case e (string-match-p "ABC" "ab" 7) (error e))
       (condition-case e (string-match-p nil "ab" 0.0) (error e))
       (condition-case e (decode-char 'foo -7) (error e))
       (condition-case e (prin1-to-string "x" nil 3) (error e))
       (condition-case e (prin1-to-string "x" nil '(quote sym)) (error e))
       (condition-case e (prin1-to-string "x" nil '((a . 1))) (error e))
       (condition-case e (string-to-number "a" "b") (error e))
       (condition-case e (string-to-number "ABC" 97) (error e))
       (condition-case e (string-trim 65 nil '("a" "b")) (error e))
       (condition-case e (copy-sequence '(1 . 2)) (error e))
       (condition-case e (delete 1 '(1 . 2)) (error e))
       (condition-case e (plist-put '(1 . 2) 1 2) (error e))
       (condition-case e (alist-get 1 '(1 . 2)) (error e))
       (condition-case e (concat "x" '("a")) (error e))
       (condition-case e (string-to-list 5) (error e))
       (string-to-list '(1)) (string-to-list [1 2]) (string-to-list "ab")
       (condition-case e (string-suffix-p 1.5 0.0) (error e))
       (help-add-fundoc-usage 0 '("a" "b")) (help-add-fundoc-usage t t)
       (help-add-fundoc-usage "d" '(a &optional b))
       (json-serialize nil) (json-serialize '((a . 1) (b . "x")))
       (json-serialize '(:a 1 :b 2)) (json-serialize [1 "a" t])
       (condition-case e (json-serialize '(1 2 . 3)) (error e))
       (condition-case e (seq-empty-p "x" 0) (error e))
       (seq-sort #'< '(3 1 2)) (seq-sort #'< [3 1 2]) (seq-sort #'< "cab")
       (condition-case e (base64-decode-string "ABC") (error e))
       (condition-case e (base64-decode-string "A!BC") (error e))
       (base64-decode-string "AB==")
       ;; Raw-byte round trip.  Every base64 case above this line is ASCII,
       ;; which is exactly why a real defect survived here: the decoder built
       ;; each output byte with `char-to-string', so a byte >= 128 came back
       ;; as its two-byte UTF-8 form and the pair did not round-trip at all
       ;; for binary input.  ASCII never notices.  These do.
       ;;
       ;; Only DERIVED values are compared -- an encode result, an `equal', a
       ;; byte count -- never a decoded binary string: this gate diffs printed
       ;; output, and a raw byte string prints differently on the two sides for
       ;; reasons unrelated to the decoder.  A byte-by-byte list is also NOT
       ;; taken: `string-byte' does not exist in a real Emacs, and `append' on
       ;; a unibyte string answers (521 640 1 1835048 0 0) on this runtime
       ;; against (200 201 202 0 1 255) in Emacs -- a separate, real defect in
       ;; string-to-list conversion, out of scope here.  The `equal' case below
       ;; already fails if a single byte is wrong.
       (base64-encode-string (unibyte-string 200 201 202))
       ;; Exact output sizing crosses both padding cases and the former
       ;; 128-triple chunk boundary, preserving raw bytes and ASCII output.
       (mapcar (lambda (n)
                 (let ((encoded (base64-encode-string
                                 (apply #'unibyte-string (make-list n 255)) t)))
                   (list (length encoded) (multibyte-string-p encoded)
                         (substring encoded (max 0 (- (length encoded) 4))))))
               '(0 1 2 3 383 384 385))
       (equal (unibyte-string 200 201 202)
              (base64-decode-string (base64-encode-string
                                     (unibyte-string 200 201 202))))
       (string-bytes (base64-decode-string
                      (base64-encode-string (unibyte-string 200 201 202 0 1 255))))
       (equal (apply #'unibyte-string (number-sequence 0 255))
              (base64-decode-string
               (base64-encode-string (apply #'unibyte-string
                                            (number-sequence 0 255)))))
       (condition-case e (seq-concatenate '(1 2 3) 'foo) (error e))
       (condition-case e (mapc t '(1 2 . 3)) (error e))
       (condition-case e (mapcar 7 '(1 . 2)) (error e))
       (condition-case e (mapcar 'nelisp-no-such-fn '(1 . 2)) (error e))
       (condition-case e (mapcan 7 '(1 . 2)) (error e))
       (condition-case e (mapc 7 '(1 . 2)) (error e))
       (condition-case e (mapconcat 7 '(1 . 2) "") (error e))
       (condition-case e (assoc-string "" '(1) '(1)) (error e))
       (condition-case e (error-message-string nil) (error e))
       (condition-case e (error-message-string "") (error e))
       (error-message-string '(error "x"))
       (error-message-string '(wrong-type-argument stringp 1))
       (condition-case e (string-search "a" "bab" 1.5) (error e))
       (condition-case e (string-search "a" "bab" 9) (error e))
       (condition-case e (aref [1] "x") (error e))
       (condition-case e (seq-min []) (error e))
       (condition-case e (seq-max "") (error e))
       (condition-case e (min) (error e))
       (substring "abcd") (substring [1 2])
       (condition-case e (substring -7) (error e))
       (condition-case e (substring "abc" 1 "z") (error e)))

 ;; Two more seeds of the same sweep.  Several of these are the second half
 ;; of a rule whose first half was already fixed -- the predicate for
 ;; `seq-take''s N depends on whether SEQ is a list, `butlast' answers its
 ;; argument unlooked-at for a non-positive N, and nil and t are symbols
 ;; that `fset' has to accept even though they carry their own tags.
 (list (condition-case e (seq-take '((a . 1)) :key) (error e))
       (condition-case e (seq-take '(1) "abc") (error e))
       (condition-case e (seq-take 12354 '(1 2 3)) (error e))
       (condition-case e (seq-take 12354 5) (error e))
       (condition-case e (seq-drop '(1) :key) (error e))
       (butlast -7 -7) (condition-case e (butlast -7) (error e))
       (butlast '(1 2 3) 1)
       (buffer-live-p []) (buffer-live-p 5)
       (boundp nil) (boundp t) (boundp :k) (boundp 'no-such-var-xyz)
       (condition-case e (ceiling 65 0.0) (error e))
       (condition-case e (floor 1 0) (error e))
       (condition-case e (truncate 1 0) (error e))
       (condition-case e (round 1 0) (error e))
       (floor 7 2) (round 7 2) (ceiling 7 2)
       (assoc-string t '(1 . 2)) (assoc-string '(1) '(1) "")
       (assoc-string "a" '("a" "b"))
       (condition-case e (seq-mapcat 7 [] "abc") (error e))
       (seq-mapcat #'list '(1 2) 'vector)
       (condition-case e (json-serialize (list 'quote 'sym)) (error e))
       ;; No (fset t ...) here: it ASSIGNS t's function cell, and a later
       ;; case in this same list then calls t and reports a different error.
       ;; The cases have to be independent of the order they are read in.
       (condition-case e (fset nil 1) (error e))
       (condition-case e (fset 5 1) (error e))
       (condition-case e (defalias nil "x") (error e))
       (condition-case e (vconcat '(1 . 2)) (error e)) (vconcat '(1 2) [3])
       (condition-case e (string-to-list '(1 2 . 3)) (error e))
       (condition-case e (file-truename "abc" nil "[a-z]+") (error e))
       (condition-case e (file-truename "abc" nil '(1)) (error e))
       (condition-case e (lsh -1 t) (error e))
       (condition-case e (lsh 1 t) (error e))
       (condition-case e (lsh "a" 1) (error e))
       (condition-case e (delete 1 '(1 . 2)) (error e))
       (condition-case e (delete nil '(1 . 2)) (error e))
       (condition-case e (/ 1.5 nil) (error e))
       (condition-case e (macroexp--fgrep '(1 2 . 3) 48) (error e))
       (executable-find "")
       (string-replace "a.b*c" 7 "ABC") (string-replace "abc" '(1 2 . 3) "a")
       (condition-case e (string-suffix-p [1 2 3] "ABC" "x") (error e))
       (log 0.0) (log 2 -7) (log 8 2)
       (condition-case e (seq-mapn 't '(1 2 . 3)) (error e))
       (seq-mapn 48 nil) (seq-mapn #'+ '(1 2) '(3 4))
       (condition-case e (memql 1 '(1 2 . 3)) (error e))
       (memql 2 '(1 2 3))
       (condition-case e (number-sequence 1 '(1 2 3) ["a"]) (error e))
       (number-sequence '(quote sym)) (number-sequence 1 3)
       (special-variable-p nil) (special-variable-p 'foo)
       (prefix-numeric-value '((a . 1))) (prefix-numeric-value '(4))
       (condition-case e (plist-put '(1) 100 32) (error e))
       (plist-member '(1) 100)
       (seq-partition "abc" 2) (seq-partition [1 2 3] 2)
       (condition-case e (unibyte-string -1 (list 'quote 'sym)) (error e))
       (condition-case e (string-chop-newline -7) (error e))
       (string-chop-newline nil) (string-chop-newline "a\n"))

 ;; The long tail, one seed at a time.  Several are the SECOND half of a
 ;; rule: `fround' rounds a half to even like `round' (not away from zero),
 ;; `seq-take' checks N differently depending on whether SEQ is a list, and
 ;; `fset' may set nil's function cell to nil but not to anything else.
 (list (fround -1.5) (fround 1.5) (fround 2.5) (fround -2.5) (fround 1.4)
       (seq-empty-p '(1 . 2)) (seq-empty-p nil) (seq-empty-p "") (seq-empty-p "a")
       (condition-case e (delete-directory "no-such-dir-xyz") (error e))
       (delete-directory "no-such-dir-xyz" t)
       (help-add-fundoc-usage "x" '(a)) (help-add-fundoc-usage "x\n" '(a))
       (help-add-fundoc-usage t '((a . 1) (b . 2)))
       (help-add-fundoc-usage nil '(a (b c)))
       (condition-case e (assoc :key '((a . 1)) 0.0) (error e))
       (condition-case e (assoc " a b " '(1 2 . 3) "[a-z]+") (error e))
       (assoc '(1 2 3) '(1 2 3) "ABC") (assoc "a" '(("a" . 1)))
       (condition-case e (append '(1 . 2) []) (error e)) (append '(1 2) '(3))
       (condition-case e (delq 'foo '(1 2 . 3)) (error e))
       (condition-case e (remq t '(1 . 2)) (error e))
       (condition-case e (generate-new-buffer "") (error e))
       (condition-case e (read-from-string "abc" 100) (error e))
       (read-from-string "abc" -1) (read-from-string "abc" nil)
       (condition-case e (concat '("a" "b") 'foo) (error e))
       (condition-case e (concat ["a" "b"] 7) (error e))
       (condition-case e (concat "x" 'foo) (error e))
       (condition-case e (concat "x" '(1 . 2)) (error e))
       (concat "ab" "cd") (concat '(97 98))
       (mod 0 0.0) (mod 32 0.0) (mod 5.5 2.0) (mod -5.5 2.0)
       (condition-case e (mod 5 0) (error e))
       (sort (list 3 1 2) nil) (sort [3 1 2] nil)
       (condition-case e (sort "cab" nil) (error e))
       (seq-sort nil "a.b*c") (seq-sort #'< '(3 1 2))
       (condition-case e (regexp-opt [1 2 3]) (error e))
       (regexp-opt '("a" "b"))
       (elt '(a b) -1) (nth -1 '(a b))
       (condition-case e (elt "ab" -1) (error e))
       (expt 4 1.5) (expt 2.0 3.0) (expt 2 0.5) (expt 0 1.5) (expt 0 0.0)
       (condition-case e (fset nil 1) (error e)) (fset nil nil)
       (condition-case e (defalias nil 1) (error e)) (defalias nil nil)
       (string-prefix-p " a b " nil) (string-prefix-p "a" nil)
       (condition-case e (string-prefix-p nil "a") (error e))
       (macroexp--fgrep '(1 2 3) '(1)) (macroexp--fgrep '((a . 1)) '(a))
       (macroexp--fgrep '((a . 1)) '(f)) (macroexp--fgrep '(a b) '(a))
       (seq-drop :key 0.0) (condition-case e (seq-drop :key 1) (error e))
       (locate-file "x" '(1 . 2))
       (macroexp-parse-body '("a" "b")) (macroexp-parse-body '((f) (g)))
       (macroexp-parse-body '("only"))
       (macroexp-parse-body '("d" (declare (x)) (f)))
       (boundp nil) (boundp t) (boundp :k) (boundp 'no-such-var-xyz)
       (buffer-live-p []) (buffer-live-p 5)
       (butlast -7 -7) (condition-case e (butlast -7) (error e))
       (condition-case e (seq-mapcat "" t 't) (error e))
       (condition-case e (seq-mapcat -1.5 "[a-z]+" 0) (error e))
       (condition-case e (seq-mapcat 7 [] "abc") (error e))
       (seq-mapcat #'list '(1 2) 'vector)
       (macroexpand '(1) "abc") (condition-case e (macroexpand '(a) "abc") (error e))
       (condition-case e (string-suffix-p [1 2 3] "ABC" "x") (error e))
       (log 0.0) (log 2 -7) (log 8 2) (log 7 1.5) (log 2.0) (log 10.0)
       (exp -1.5) (exp 0) (exp 1) (exp 2.5) (exp -0.1)
       (sqrt 2) (sqrt 32) (sqrt 123456.789)
       (special-variable-p nil) (special-variable-p 'foo)
       (prefix-numeric-value '((a . 1))) (prefix-numeric-value '(4))
       (condition-case e (plist-put '(1) 100 32) (error e))
       (plist-put (list 1 2 3) 1 9) (plist-member '(1) 100)
       (plist-get '(1 . 2) 1) (plist-get '(a 1) 'a)
       (seq-partition "abc" 2) (seq-partition [1 2 3] 2)
       (condition-case e (unibyte-string -1 (list 'quote 'sym)) (error e))
       (condition-case e (string-chop-newline -7) (error e))
       (condition-case e (vconcat '(1 . 2)) (error e))
       (condition-case e (string-to-list '(1 2 . 3)) (error e))
       (condition-case e (file-truename "abc" nil "[a-z]+") (error e))
       (condition-case e (lsh -1 t) (error e)) (condition-case e (lsh 1 t) (error e))
       (condition-case e (/ 1.5 nil) (error e))
       (condition-case e (seq-mapn 't '(1 2 . 3)) (error e))
       (seq-mapn 48 nil) (seq-mapn #'+ '(1 2) '(3 4))
       (condition-case e (memql 1 '(1 2 . 3)) (error e)) (memql 2 '(1 2 3))
       (condition-case e (number-sequence 1 '(1 2 3) ["a"]) (error e))
       (number-sequence '(quote sym)) (number-sequence 1 3)
       (executable-find "")
       (string-replace "a.b*c" 7 "ABC") (string-replace "abc" '(1 2 . 3) "a")
       (error-message-string (list 'quote 'sym))
       (error-message-string '(nosuchcond 1 2)))

 ;; The last of the long tail.  Two of these are the same shape twice over:
 ;; a NEGATIVE count asks for nothing rather than for everything (`last',
 ;; `butlast', `seq-take'), and "cannot read" is a different condition from
 ;; "is not there" (`byte-compile-file').
 (list (last '(1 2 . 3) -1) (last '(1 2 . 3) 1) (last '(1 2 3) 1) (last '(1 2 . 3))
       (help-split-fundoc "abc" "a" t) (help-split-fundoc "abc" "a")
       (condition-case e (seq-partition '(1 2 . 3) 1) (error e))
       (seq-partition '(1 2 3) 2)
       (locate-file "" '(1) 32) (locate-file "x" '("a") '("b"))
       (condition-case e (json-serialize '(1)) (error e))
       (condition-case e (json-serialize '(1 . 2)) (error e))
       (condition-case e (json-serialize '(1 2 . 3)) (error e))
       (json-serialize '((a . 1))) (json-serialize '(:a 1))
       (condition-case e (seq-drop ["a" "b"] nil) (error e))
       (condition-case e (seq-drop nil nil) (error e))
       (seq-drop '(1 2 3) 1) (seq-drop :key 0.0) (seq-take '(1 2 3) 2)
       (condition-case e (number-sequence -7 1.5 0.0) (error e))
       (condition-case e (define-error ["a" "b"] "a" '((a . 1) (b . 2))) (error e))
       (condition-case e (define-error 'e-unknown-parent "m" '(no-such-signal)) (error e))
       (condition-case e (defalias 'cyc-a 'cyc-a) (error e))
       (condition-case e (fset 'cyc-b 'cyc-b) (error e))
       (condition-case e (file-truename "x" 1) (error e))
       (condition-case e (file-truename "x" '(quote sym)) (error e))
       (condition-case e (lsh -1.5 [1 2 3]) (error e))
       (condition-case e (lsh 1.5 1) (error e))
       (condition-case e (elt '(1 . 2) 12354) (error e))
       (elt '(a b) -1)
       ;; `fmakunbound' is `(fset SYM nil)', so a nil function cell IS the
       ;; unbound state: the call must name the SYMBOL.  Measured 2026-08-20 --
       ;; the direct-call path answered `(void-function nil)' while `funcall'
       ;; and `apply' answered correctly, so all three are pinned here.
       (progn (fset 'par-fn-1 (lambda (y) y)) (fmakunbound 'par-fn-1)
              (condition-case e (par-fn-1 1) (error e)))
       (progn (fset 'par-fn-2 (lambda (y) y)) (fmakunbound 'par-fn-2)
              (condition-case e (funcall 'par-fn-2 1) (error e)))
       (progn (fset 'par-fn-3 (lambda (y) y)) (fmakunbound 'par-fn-3)
              (condition-case e (apply 'par-fn-3 '(1)) (error e)))
       ;; A void function cell reads back as nil; it does not signal.
       (symbol-function 'par-never-defined)
       (progn (fset 'par-fn-4 nil)
              (list (fboundp 'par-fn-4) (symbol-function 'par-fn-4)))
       (fmakunbound 'par-fn-5)
       (condition-case e (fmakunbound "s") (error e))
       (progn (fset 'par-fn-6 (lambda (y) (* y 3))) (par-fn-6 4))
       ;; `format' flags.  The zero-pad guard asked whether the first character
       ;; was a DECIMAL digit, which is false for hex output beginning a-f, so
       ;; "%02x" of 10 space-padded to " a".  `#' was scanned and thrown away.
       ;; `+' and a leading space were wired to d/f/e/g only.
       (format "%02x" 10) (format "%04X" 255) (format "%05x" -255)
       (format "%#x" 10) (format "%#X" 255) (format "%#o" 8)
       (format "%#x" 0) (format "%#o" 0) (format "%#05x" 10) (format "%#x" -10)
       (format "%#5x" 10) (format "%#-5x|" 10)
       (format "%+05x" 10) (format "% 05x" 10) (format "%+i" 5)
       (format "%#d" 5) (format "%05s" "ab") (format "%08.3f" 1.5)
       ;; A wrong-typed argument reached the native delegate, which formatted
       ;; whatever bits it was handed: (format "%o" [1]) answered a raw pointer
       ;; value and (format "%d" nil) answered 0.  Emacs signals for both.
       (condition-case e (format "%d" "s") (error e))
       (condition-case e (format "%d" nil) (error e))
       (condition-case e (format "%o" [1]) (error e))
       (condition-case e (format "%e" "s") (error e))
       (condition-case e (format "%c" "a") (error e))
       (condition-case e (format "%c" 65.0) (error e))
       (condition-case e (format "%c" -1) (error e))
       (condition-case e (format "%x" t) (error e))
       (format "%c" 65) (format "%d" 2.0)
       ;; `#' on %g keeps the trailing zeros %g strips, and keeps the point
       ;; even when nothing follows it.
       (format "%#g" 1.0) (format "%#g" 0.0) (format "%#g" 0.0001)
       (format "%#g" 0.00001) (format "%#.3g" 1.0) (format "%#.1g" 1.0)
       (format "%#.1g" 1.0e20) (format "%#010.3g" 1.0) (format "%#g" 100000.0)
       (format "%#g" 1000000.0) (format "%#.2g" 0.000123) (format "%#g" -2.5)
       ;; Emacs accepts s S d i o x X e f g c and %% only.  The C uppercase
       ;; spellings got through because the conversion character was handed
       ;; straight to the native delegate, and an unknown one answered the
       ;; SPEC STRING itself.  (%a / %A stay accepted -- deliberate NeLisp
       ;; superset, Doc 159 sec 11.)
       (condition-case e (format "%G" 1.0) (error e))
       (condition-case e (format "%E" 1.0) (error e))
       (condition-case e (format "%F" 1.0) (error e))
       (condition-case e (format "%b" 5) (error e))
       (condition-case e (format "%z" 5) (error e))
       ;; A format string that stops inside a specifier is an error, not a
       ;; literal "%".
       (condition-case e (format "%") (error e))
       (condition-case e (format "%5") (error e))
       (condition-case e (format "%.") (error e))
       (format "%i" 5) (format "a%%b")
       ;; %a / %A were a deliberate NeLisp superset (C99 hex-float, Doc 159
       ;; sec 11) until 2026-08-21.  Emacs rejects them, so a program that
       ;; formats here and signals there was a divergence too; parity won.
       (condition-case e (format "%a" 1.0) (error e))
       (condition-case e (format "%A" 1.0) (error e))
       (condition-case e (format "%.3a" 1.5) (error e))
       (condition-case e (format "%#a" 1.0) (error e))
       ;; Doc 188 §4.2 (buffer unification P1).  `with-temp-buffer' uses an
       ;; auto-named, caller-invisible buffer, so it cannot collide with
       ;; the `generate-new-buffer "x"'/`" a b "' calls earlier in this
       ;; file.  `insert'/`buffer-string' round-tripped "" before this
       ;; phase (Doc 188 §1.3's disconnected-variable bug); `point-max'
       ;; was hardcoded to 1 regardless of content.  `point-min' is
       ;; already-correct anchor: must not regress the one thing that was
       ;; already right.
       (with-temp-buffer (insert "abc") (buffer-string))
       (with-temp-buffer (insert "abcdef") (goto-char 3) (point))
       (with-temp-buffer (insert "ab") (point-min))
       (with-temp-buffer (insert "hi") (point-max))
       ;; Doc 188 §4.2 (buffer unification P2).  `current-buffer'/
       ;; `set-buffer'/`buffer-substring'/`erase-buffer' were all
       ;; void-function before this phase.  Each form is self-contained
       ;; inside its own `with-temp-buffer', so it cannot disturb the
       ;; ambient current buffer for anything else in this file (same
       ;; discipline as the P1 forms just above).
       (with-temp-buffer
         (let ((outer (current-buffer)))
           (with-temp-buffer (set-buffer outer) (eq (current-buffer) outer))))
       ;; `buffer-substring' accepts START/END in either order -- both
       ;; answers collected into one form so a single printed value
       ;; covers both edges.
       (with-temp-buffer
         (insert "hello")
         (list (buffer-substring 2 4) (buffer-substring 4 2)))
       (with-temp-buffer (insert "abc") (erase-buffer) (buffer-string))
       ;; Doc 186 P0/P1: char-table constructor/accessor layer.  Not a
       ;; native/prelude shadow case (there is no prelude definition to
       ;; shadow -- these two names live only in the standalone's own
       ;; `bf_*' dispatch), but the gate's own contract is "byte-identical
       ;; printed output on both sides" regardless, and these are the
       ;; doc's own §6.2 parity forms.
       (char-table-p (make-char-table 'test))
       (aref (make-char-table 'test 'D) ?a)
       ;; `float-time' TIME.  The standalone's arm took no argument at all
       ;; and answered the wall clock for every call, so (float-time 5) was
       ;; ~1.79e9 here and 5.0 in Emacs -- a cross-substrate divergence that
       ;; only a live comparison catches, since host Emacs has a correct
       ;; `float-time' of its own and any host-only test stays green either
       ;; way.  Not a native/prelude shadow case (there is no prelude
       ;; `float-time' to shadow); the gate's contract is byte-identical
       ;; printed output on both sides regardless.
       ;;
       ;; No form here reads the clock: a wall-clock answer cannot be
       ;; compared against another process's wall-clock answer, and the one
       ;; thing this file must NOT do is print a value that differs on every
       ;; run.  `(float-time)' with no argument is covered by
       ;; test/nelisp-float-time-arg-test.el instead.
       (float-time 5) (float-time 0) (float-time -1) (float-time 0.25)
       (float-time '(0 5 0 0)) (float-time '(0 5)) (float-time '(1 0))
       (float-time '(0 -5)) (float-time '(0 5 500000))
       (float-time '(0 5 -500000)) (float-time '(0 0 0 500000000000))
       ;; Elements past index 3 are ignored without being type-checked; a
       ;; non-cons tail simply ends the list rather than signalling.
       (float-time '(1 2 3 4)) (float-time '(1 2 3 4 5))
       (float-time '(1 2 3 . 4))
       (float-time '(27278 123 456789 987654))
       ;; (TICKS . HZ), the `current-time-list' = nil shape.
       (float-time '(1 . 4)) (float-time '(3 . 1))
       (float-time '(1 . 1000000000000))
       ;; A TIME that cannot be decoded signals; it does not answer.
       (condition-case e (float-time "x") (error e))
       (condition-case e (float-time t) (error e))
       (condition-case e (float-time [1 2]) (error e))
       (condition-case e (float-time '(1)) (error e))
       (condition-case e (float-time '(1 . -4)) (error e))
       (condition-case e (float-time '(1 . 0)) (error e))
       (condition-case e (float-time '(1 . 2.0)) (error e))
       (condition-case e (float-time '(0 5.0)) (error e)))
 ;; The empty-table literal Emacs 30+ writes -- `#s(hash-table test equal)',
 ;; no `size', no `data' -- and the shorter shapes around it.  The native
 ;; parser dereferenced NULL on it (2026-09-06, savehist's
 ;; `projectile-project-command-history'), and `puthash' into the table it
 ;; built stored nothing.  `read' on a string is the native parser in both
 ;; halves; `read-from-string' is the prelude's own reader once loaded, so
 ;; the two readers are held to the same count, test and mutability here.
 ;; `hash-table-test' of a literal with no `test' is left out: Emacs answers
 ;; `eql', the standalone records no default.
 (let ((h (read "#s(hash-table test equal)")))
   (list (hash-table-p h) (hash-table-count h) (hash-table-test h)
         (puthash "k" 9 h) (gethash "k" h) (hash-table-count h)))
 (let ((h (car (read-from-string "#s(hash-table test equal)"))))
   (list (hash-table-count h) (puthash "k" 9 h) (gethash "k" h) (hash-table-count h)))
 (hash-table-count (read "#s(hash-table)"))
 (hash-table-count (car (read-from-string "#s(hash-table size 65 test equal rehash-size 1.5 rehash-threshold 0.8125 data ())")))
 ;; Doc 201 §6.17: `eq' is identity for strings, as in Emacs, and every
 ;; comparison built on it inherits that -- `memq'/`memql'/`assq'/`rassq'/
 ;; `delq'/`remq'/`plist-*', eq- and eql-tables, `eql', `catch' tags,
 ;; `sxhash-eq'.  Before the fix the standalone's `bf_eq2' compared string
 ;; CONTENTS, so the forms below answered t / ("s") / ("s" . 1) / 1 here and
 ;; nil in Emacs.  Two literals or two copies are two objects on both sides;
 ;; one binding is one object on both sides; mutation through one name is
 ;; seen through the other.  No form prints a float or a hash value: `/='
 ;; and `=' reduce the hashes to a boolean, since the numbers themselves are
 ;; not specified by Emacs.
 (eq (copy-sequence "ab") (copy-sequence "ab"))
 (eq "ab" (concat "a" "b"))
 (let ((a (copy-sequence "q"))) (list (eq a a) (eq a (car (list a)))))
 (memq (copy-sequence "s") (list "s"))
 (let ((a (copy-sequence "s"))) (memq a (list "x" a)))
 (memql (copy-sequence "s") (list "s"))
 (assq (copy-sequence "s") (list (cons "s" 1)))
 (rassq (copy-sequence "s") (list (cons 1 "s")))
 (delq (copy-sequence "s") (list "s" 2))
 (remq (copy-sequence "s") (list "s" 2))
 (plist-get (list "s" 1) "s")
 (plist-put (list "s" 1) (copy-sequence "s") 2)
 (plist-member (list "s" 1) (copy-sequence "s"))
 (plist-get '(a 1 b nil) 'b)
 (plist-member '(a 1 b nil) 'b)
 (plist-get '(a 1 . tail) 'z)
 (condition-case e (plist-member '(a 1 . tail) 'z) (error (car e)))
 (plist-get '("KEY" 7) "key" 'string-equal-ignore-case)
 (let ((h (make-hash-table :test 'eq)) (k (copy-sequence "k")))
   (puthash k 1 h)
   (list (gethash (copy-sequence "k") h) (gethash k h) (hash-table-count h)))
 (let ((h (make-hash-table :test 'eql)) (k (copy-sequence "k")))
   (puthash k 1 h)
   (list (gethash (copy-sequence "k") h) (gethash k h)))
 (let ((h (make-hash-table :test 'equal)) (k (copy-sequence "k")))
   (puthash k 1 h)
   (list (gethash (copy-sequence "k") h) (gethash k h)))
 (eql "s" (copy-sequence "s"))
 (let ((s (copy-sequence "s"))) (eql s s))
 (eql 1.0 1) (eql 7 7) (eql 0.0 -0.0)
 ;; A `catch' tag is matched by identity too.  The other half -- a throw to
 ;; an equal-but-distinct string signals `no-catch' -- cannot be written
 ;; here: the standalone's `throw' unwinds past `condition-case' on its way
 ;; to the top level (a separate divergence), so the value would never be
 ;; printed.  test/nelisp-eq-identity-test.el asserts it on the process.
 (let ((tag (copy-sequence "x"))) (catch tag (throw tag 2)))
 (/= (sxhash-eq (copy-sequence "abc")) (sxhash-eq (copy-sequence "abc")))
 (let ((s (copy-sequence "abc"))) (= (sxhash-eq s) (sxhash-eq s)))
 (let* ((a (copy-sequence "ab")) (b a)) (aset a 0 ?z) (list a b (eq a b)))
 ;; Retained payload survives collection alongside page-sized garbage.
 (let ((keep (vector (make-string 131072 65))) (i 0))
   (while (< i 4)
     (make-string 262144 66)
     (setq i (1+ i)))
   (garbage-collect)
   (list (length (aref keep 0)) (aref (aref keep 0) 131071)))
 ;; Retain a multi-page raw payload and boxed children across collection.
 ;; Conservative page predecessors must preserve the same owning block.
 (let ((keep (vector (make-string 4194304 65) (list 1 (vector 2 3)))))
   (garbage-collect)
   (list (length (aref keep 0)) (aref (aref keep 0) 4194303)
         (aref keep 1)))
 ;; A variable-only mirror entry carries the runtime's internal unbound
 ;; function sentinel in slot 1.  It must behave exactly like an absent
 ;; function cell at every public lookup/call boundary, never escape as
 ;; `nelisp--unbound-marker'.  This is the shape that blocked `(evil-mode 1)'.
 (progn
   (defconst par-variable-only-function-cell nil)
   (list
    (symbol-function 'par-variable-only-function-cell)
    (condition-case e (par-variable-only-function-cell 1)
      (void-function (cadr e)))
    (condition-case e (funcall 'par-variable-only-function-cell 1)
      (void-function (cadr e)))
    (condition-case e (apply 'par-variable-only-function-cell '(1))
      (void-function (cadr e)))))
;; A function cell does not bind the same symbol's value cell.
(progn
  (defun par-function-only-value-cell () 1)
  (list (condition-case e par-function-only-value-cell (void-variable e))
        (condition-case e (symbol-value 'par-function-only-value-cell)
          (void-variable e))
        (boundp 'par-function-only-value-cell)
        (par-function-only-value-cell)))
;; Native filtered capture must retain lexical cell identity across an inner
;; shadow, mutation, and GC.  Explicit lexical eval also fixes the host mode.
(eval '(let* ((par-capture-cell (list 7))
              (saved par-capture-cell)
              (reader (lambda () par-capture-cell)))
         (let ((par-capture-cell (list 9)))
           (garbage-collect)
           (setcar saved 8)
           (list (funcall reader) par-capture-cell
                 (eq saved (funcall reader))))) t)
;; Pair-backed cells yield their value WORD through captured closures.
(mapcar (lambda (value)
          (eval '(let ((reader (lambda () par-explicit-captured-word)))
                   (garbage-collect) (funcall reader))
                (list (cons 'par-explicit-captured-word value))))
        '(nil t 0 -7))
;; A declared special is looked up at call time, not captured by a closure.
(eval '(progn
         (defvar par-dynamic-value 0)
         (let ((inside
                (let ((par-dynamic-value 7))
                  (setq par-dynamic-reader (lambda () par-dynamic-value))
                  (list (boundp 'par-dynamic-value)
                        (symbol-value 'par-dynamic-value)))))
           (list inside (funcall par-dynamic-reader)
                 (let ((par-dynamic-value 9)) (funcall par-dynamic-reader))
                 par-dynamic-value))) t)
;; Callees and closures created in them must not inherit caller lexical cells.
(eval '(progn
         (setq par-call-global 1)
         (defvar par-call-special 2)
         (defun par-call-factory () (lambda () (list par-call-global par-call-special)))
         (let ((par-call-global 9) (par-call-special 7))
           (setq par-call-reader (par-call-factory))
           (list (funcall par-call-reader)
                 (progn (garbage-collect) (funcall par-call-reader))))) t)
;; Sequential rebinding preserves cells captured before the new binding.
(eval '(let* ((par-star-cell (list 1))
              (reader (lambda () par-star-cell))
              (par-star-cell (progn (garbage-collect) (list 2))))
         (list par-star-cell (funcall reader))) t)
(eval '(let* ((par-star-mixed 1)
              (declared (defvar par-star-mixed 0))
              (par-star-mixed 2))
         (list par-star-mixed (symbol-value 'par-star-mixed))) t)
;; A local special declaration is captured without becoming a global flag.
(eval '(progn
         (setq par-local-reader
               (let ((par-local-cell 'saved))
                 (defvar par-local-special)
                 (lambda ()
                   (let ((par-local-special 7))
                     (list par-local-cell (boundp 'par-local-special)
                           (symbol-value 'par-local-special))))))
         (garbage-collect)
         (list (funcall par-local-reader)
               (special-variable-p 'par-local-special)
               (let ((par-local-special 9)) (boundp 'par-local-special)))) t)
;; Voiding a dynamic value preserves its declaration and function cell.
(eval '(progn
         (defvar par-unbound-value 3)
         (defun par-unbound-value () 5)
         (list
          (let ((par-unbound-value 7))
            (makunbound 'par-unbound-value)
            (list (boundp 'par-unbound-value)
                  (condition-case nil par-unbound-value (void-variable 'void))
                  (par-unbound-value)))
          par-unbound-value (special-variable-p 'par-unbound-value))) t)
;; A void dynamic local is initialized even when the global default is bound.
(eval '(progn
         (defvar par-void-init 3)
         (list (let ((par-void-init 7))
                 (makunbound 'par-void-init)
                 (defvar par-void-init (progn (garbage-collect) 9))
                 par-void-init)
               par-void-init)) t)
;; Public expansion preserves native declaration semantics.
(eval '(progn
         (condition-case nil (defvar par-expand-default (error "declare"))
           (error nil))
         (list (macroexpand '(defvar par-expand-shape 9))
               (let ((par-expand-default 7))
                 (eval (macroexpand '(defvar par-expand-default 9)))
                 par-expand-default)
               par-expand-default)) t)
;; defconst initializes the current dynamic value and declares afterwards.
(eval '(progn
         (defvar par-const-local 3)
         (defconst par-const-order (special-variable-p 'par-const-order))
         (list (let ((par-const-local 7))
                 (defconst par-const-local (progn (garbage-collect) 9))
                 par-const-local)
               par-const-local par-const-order
               (special-variable-p 'par-const-order))) t)
;; Source hash tables retain explicitly opted-in symbol keys across collection.
(eval '(progn
         (unless (fboundp 'nelisp--make-record)
           (defun nelisp--make-record (tag &rest slots) (apply #'record tag slots)))
         (unless (fboundp 'nelisp--record-ref)
           (defun nelisp--record-ref (record index) (aref record (1+ index))))
         (unless (fboundp 'nelisp--record-set)
           (defun nelisp--record-set (record index value) (aset record (1+ index) value)))
         (load (expand-file-name "lisp/nelisp-stdlib-fast-hash.el") nil t)
         (let ((table (nelisp--fast-hash-make 1))
               (a (make-symbol "same")) (b (make-symbol "same")))
           (nelisp--fast-hash-put table "same" 0)
           (nelisp--fast-hash-put table a 1 t)
           (nelisp--fast-hash-put table b 2 t)
           (garbage-collect)
           (list (nelisp--fast-hash-get table "same")
                 (nelisp--fast-hash-get table a nil t)
                 (nelisp--fast-hash-get table b nil t)
                 (nelisp--fast-hash-count table)))) t)
;; Interned keyword edges stay compatible with uninterned identity values.
(list (keywordp (intern ":")) (keywordp :probe) (keywordp 'plain)
      (intern-soft t) (intern-soft nil))
(let ((a (make-symbol ":same")) (b (make-symbol ":same"))
      (table (make-hash-table :test 'equal)))
  (puthash a 1 table)
  (puthash b 2 table)
  (garbage-collect)
  (list (symbol-name a) (keywordp a) (intern-soft a) (eq a b)
        (gethash a table) (gethash b table)))
;; The standalone may reload its canonical bootstrap library; Emacs keeps
;; its own native special forms. Compare declaration expansion afterward.
(progn
  (when (boundp 'nelisp--native-declaration-macros)
    (load (expand-file-name "lisp/nelisp-stdlib-eval-special.el") nil t))
  (list (equal (macroexpand '(defvar parity-reloaded-var 7))
               '(defvar parity-reloaded-var 7))
        (equal (macroexpand '(defconst parity-reloaded-const 9))
               '(defconst parity-reloaded-const 9))))
;; Source hash buckets match native UTF-8 byte hashing, including non-power
;; of two bucket counts. Values and identity keys survive explicit rehashing.
(let ((table (nelisp--fast-hash-make 64))
      (a (make-symbol "試験")) (b (make-symbol "試験")))
  (nelisp--fast-hash-put table a 1 t)
  (nelisp--fast-hash-put table b 2 t)
  (nelisp--fast-hash-rehash! table)
  (list (nelisp--fast-hash--hash "試験" 64)
        (nelisp--fast-hash--hash "🙂" 7)
        (nelisp--fast-hash-get table a nil t)
        (nelisp--fast-hash-get table b nil t)))
;; Local declarations retain uninterned identity when a closure restores its
;; captured environment, without becoming global declarations or value cells.
(let* ((s (make-symbol "parity-captured-local"))
       (f (eval `(let ((scope 1)) (defvar ,s)
                   (lambda () (let ((,s 7)) (list ,s (boundp (quote ,s)))))) t)))
  (garbage-collect)
  (list (funcall f) (special-variable-p s) (boundp s)))
;; The private native fixture exercises the C-ABI producer against the same
;; contract as Emacs and the ordinary reader's public constructor.
(let ((a (if (fboundp 'symbol-test-jit-make)
             (symbol-test-jit-make ":shared")
           (make-symbol ":shared")))
      (b (make-symbol ":shared")))
  (garbage-collect)
  (list (symbol-name a) (symbolp a) (eq a b)
        (keywordp a) (intern-soft a)))
;; U2a primitive-family oracle: ordered stores and identity.
(let ((xs (list 'first 'second)) (v (vector 'old 'tail)))
  (set 'u2a-parity-value 41)
  (fset 'u2a-parity-function '(lambda (x) x))
  (put 'u2a-parity-value 'key 'property)
  (aset v 0 'new)
  (list (nth 1 xs) (eq (memq 'second xs) (cdr xs)) (length xs) (aref v 0)
        (symbol-value 'u2a-parity-value) (symbol-function 'u2a-parity-function)
        (get 'u2a-parity-value 'key) (substring "abcd" 1 3)))
;; U5 VM parity: overwrite/pop, offset-zero discard and preserve-high-bit.
(let* ((left (vector 'left)) (right (cons 'right 'tail))
       (replace (make-byte-code 514 (unibyte-string 178 1 135) [] 2))
       (drop (make-byte-code 514 (unibyte-string 178 0 135) [] 2))
       (keep (make-byte-code 514 (unibyte-string 182 129 135) [] 2)))
  (list (eq (funcall replace left right) right)
        (eq (funcall drop left right) left)
        (eq (funcall keep left right) right)))
;; U4b oracle: multibyte motion under narrowing and ordered motion errors.
(with-temp-buffer
  (insert "aé中\n\tb")
  (narrow-to-region 2 6)
  (goto-char 2)
  (let ((start (list (bobp) (bolp) (eobp) (eolp)
                     (eq (current-buffer) (set-buffer (current-buffer))))))
    (forward-char 1)
    (let ((word (forward-word 1)))
      (list start word (point)
            (condition-case e (forward-char 100) (error e))
            (point) (eobp) (eolp)))))
;; U4c: exact bytecodes preserve multibyte indices, narrowing and marker effects.
(with-temp-buffer
  (insert "aé中\nzb")
  (goto-char 2)
  (let ((skip (make-byte-code 514 (unibyte-string 119 135) [] 2))
        (slice (make-byte-code 514 (unibyte-string 123 135) [] 2))
        (narrow (make-byte-code 514 (unibyte-string 125 135) [] 2))
        (wide (make-byte-code 0 (unibyte-string 126 135) [] 1))
        (marker (copy-marker 3)))
    (list (funcall skip "é中" nil) (point) (funcall slice 2 marker)
          (funcall narrow 2 5) (point-min) (point-max)
          (funcall wide) (point-max))))
(with-temp-buffer
  (insert "aé中")
  (let ((remove (make-byte-code 514 (unibyte-string 124 135) [] 2))
        (marker (copy-marker 4)))
    (list (funcall remove 2 3) (buffer-string) (marker-position marker)
          (condition-case err (funcall remove 0 9)
            (error (list (car err) (eq (cadr err) (current-buffer)) (cddr err)))))))

;; C-core capacity metadata must not be mistaken for custom-test callbacks.
(let ((ordinary (make-hash-table :test 'equal :size 1)))
  (puthash "key" 42 ordinary)
  (list (gethash (copy-sequence "key") ordinary)
        (progn (remhash "key" ordinary) (gethash "key" ordinary 'absent))))
(progn
  (define-hash-table-test 'nelisp-shadow-case-fold
    (lambda (a b) (string-equal (downcase a) (downcase b)))
    (lambda (a) (sxhash-equal (downcase a))))
  (let ((custom (make-hash-table :test 'nelisp-shadow-case-fold))
        (ordinary (make-hash-table :test 'equal :size 1)))
    (puthash "KEY" 99 custom)
    (puthash "key" 42 ordinary)
    (list (gethash "key" custom) (gethash "key" ordinary))))
(let ((ordinary (make-hash-table)))
  (puthash 'key 42 ordinary)
  (list (hash-table-size ordinary)
        (condition-case err (puthash) (error err))
        (condition-case err (remhash 'key) (error err))
        (condition-case err (define-hash-table-test 1 #'eq #'sxhash) (error err))))
(let ((custom (make-hash-table :test 'nelisp-shadow-case-fold)))
  (dotimes (i 12) (puthash (format "KEY%d" i) i custom))
  (let ((copy (copy-hash-table custom)))
    (list (gethash "key11" custom) (gethash "key11" copy)
          (hash-table-test copy) (hash-table-count copy))))

;; P2.4: an exceptional-only cycle has no ordinary branch instruction.
(let ((p24-parity-calls 0))
  (fset 'p24-parity-callback
        (lambda ()
          (setq p24-parity-calls (1+ p24-parity-calls))
          (if (< p24-parity-calls 3) (throw 'p24-tag 'p24-tag) 'done)))
  (unwind-protect
      (list (funcall (make-byte-code 0 (unibyte-string 192 50 1 0 193 32 48 135)
                                     [p24-tag p24-parity-callback] 2))
            p24-parity-calls)
    (fmakunbound 'p24-parity-callback)))

;; P3.5: a serialization memo preserves bytes and expires before mutation.
(let* ((text (copy-sequence "line\n\"quoted\""))
       (node (list 'extern-call 'callee text 'env 'ticket 0 0 0 0))
       (tree (list node node))
       (print-length nil) (print-level nil) (print-circle nil)
       (print-quoted t) (print-escape-newlines t)
       (before (prin1-to-string tree))
       (shared (let ((nelisp--prn-call-cache (make-vector 4096 nil)))
                 (prin1-to-string tree))))
  (aset text 0 ?x)
  (and (equal before shared)
       (not (equal before (let ((nelisp--prn-call-cache (make-vector 4096 nil)))
                            (prin1-to-string tree))))))

;; Nil and integer defaults survive declaration/alias result transport.
(progn
  (makunbound 'par-word-default)
  (list (defvar par-word-default nil) par-word-default
        (defvaralias 'par-word-alias 'par-word-default)
        (set 'par-word-default -7)
        (symbol-value 'par-word-alias)
        (makunbound 'par-word-default)
        (boundp 'par-word-default)))
;; Array setters return the input WORD even when a bool vector stores t.
(mapcar (lambda (value)
          (let ((v (vector nil)) (bits (make-bool-vector 1 nil))
                (ct (make-char-table 'par-word-array nil)))
            (list (aset v 0 value) (aref v 0)
                  (aset bits 0 value) (aref bits 0)
                  (set-char-table-range ct '(8 . 10) value) (aref ct 9))))
        '(nil t 0 -7))

;; N4 locals must handle the small alist frame as well as promoted tables.
((lambda (par-n4-local) (backtrace--locals 1 'backtrace--locals)) 7)

;; Doc 216 S4.2: unevaluated callers own no enclosing activation locals.
((lambda (par-frame-owner)
   (list par-frame-owner (backtrace--locals 1 'backtrace--locals))) 17)

;; Recursion errors carry a singleton DATA list, not a dotted condition pair.
(let ((max-lisp-eval-depth 100))
  (condition-case par-depth-data
      ((lambda (self) (funcall self self))
       (lambda (self) (1+ (funcall self self))))
    (error par-depth-data)))

;; Char-table getters preserve canonical children across collection and cycles.
(progn
  (put 'par-char-word 'char-table-extra-slots 1)
  (let ((parent (make-char-table 'par-char-parent (concat "parent-" "value")))
        (table (make-char-table 'par-char-word nil)))
    (set-char-table-parent table parent)
    (set-char-table-extra-slot table 0 (vector (concat "extra-" "value")))
    (aset table 17 (list (concat "entry-" "value")))
    (aset table 18 table)
    (garbage-collect)
    (list (char-table-subtype table) (aref table 0) (aref table 17)
          (char-table-extra-slot table 0) (eq (aref table 18) table))))

;; Public identity of same-named record payloads survives the two table
;; writes that used to collide with private topology records: a full ASCII
;; span and a whole-table fill.
(list
 (let ((payload (record 'emacs-char-table--topology-node
                        (make-vector 128 'payload-sentinel)))
       (table (make-char-table 'par-topology-payload-ascii nil)))
   (set-char-table-range table '(0 . 127) payload)
   (and (eq (aref table 0) payload)
        (eq (aref table 17) payload)
        (eq (aref table 127) payload)))
 (let ((payload (record 'emacs-char-table--topology-node
                        (make-vector 128 'payload-sentinel)))
       (table (make-char-table 'par-topology-payload-whole nil)))
   (set-char-table-range table t payload)
   (and (eq (aref table 0) payload)
        (eq (aref table 17) payload)
        (eq (aref table 127) payload)
        (eq (aref table 128) payload)
        (eq (aref table 4096) payload))))
 ;; Physical compatibility values remain valid WORDs through catch and
 ;; construction, including nil and signed integer endpoints.
 (let ((answers nil))
   (dolist (value '(nil t 0 -7 2305843009213693951 -2305843009213693952))
     (let ((answer (catch 'abi-reader-control (throw 'abi-reader-control value))))
       (push (list (eq answer value) (not answer) (aref (vector answer) 0)) answers)))
   (nreverse answers))
 (let ((load-file-name -7)) (car (read-from-string "(#$ [#$] . #$)")))
 ;; Bytecode's evaluator entry preserves canonical results across GC and
 ;; both lexical and dynamically bound argument descriptors.
 (let ((answers nil))
   (dolist (value (list nil t -7 2305843009213693951 -2305843009213693952
                       1.25 "bytecode result" '(a . b) [nil t -7]))
     (let ((lexical (make-byte-code 0 (unibyte-string 192 135) (vector value) 1))
           (dynamic (make-byte-code '(abi-bytecode-argument)
                                    (unibyte-string 8 135) [abi-bytecode-argument] 1)))
       (garbage-collect)
       (push (list (eq (funcall lexical) value)
                   (eq (funcall dynamic value) value)) answers)))
   (nreverse answers))
 ;; G4 helpers preserve object identity through a captured lambda body and
 ;; the throw stash, while the empty body still returns nil.
 (let* ((object (vector 'abi-evaluator-helper))
        (reader (eval '(lambda () (garbage-collect) abi-helper-cell)
                      (list (cons 'abi-helper-cell object)))))
   (list (eq (funcall reader) object)
         (eq (catch 'abi-helper (throw 'abi-helper (funcall reader))) object)
         ((lambda ()))
         ((lambda () 'first -19))))
 ;; Bnth returns WORDs and preserves the reached-tail vs whole-list datum.
 (let ((answers nil))
   (dolist (index '(0 1 7 128 -1 2305843009213693952))
     (push (condition-case e
               (byte-code (unibyte-string 192 193 56 135)
                          (vector index '(a . b)) 2)
             (error e)) answers))
   (nreverse answers))
 ;; WORD-valued capture traversal keeps shared cells and excludes formals.
 (eval '(let ((saved (list 'capture)))
          (let ((read (lambda (&rest args) (list saved args)))
                (write (lambda (value) (setq saved value))))
            (funcall write '(updated))
            (garbage-collect)
            (funcall read 'first 'second))) t)
;; A named closure crosses first-call VM compilation while retaining throw
;; syntax. This is portable to GNU, where throw's normal cell is callable.
(progn
  (fset 'vsh-parity-throw (lambda (tag value) (throw tag value)))
  (unwind-protect
      (let ((answers nil))
        (dotimes (i 6)
          (push (catch 'vsh-tag (vsh-parity-throw 'vsh-tag 42)) answers))
        (nreverse answers))
    (fmakunbound 'vsh-parity-throw)))

;; GNU word-boundary opcodes accept either string edge, including punctuation.
(list (string-match "\\b@\\b" "@")
      (string-match "\\B@" "@")
      (string-match "\\b" "")
      (string-match "\\B" "")
      (string-match "\\b@\\b" " @ "))

;; Syntax mutations and inherited entries are observed through the public API.
(let* ((old-table (syntax-table))
       (parent (make-syntax-table))
       (child (make-syntax-table parent)))
  (unwind-protect
      (progn
        (set-syntax-table child)
        (modify-syntax-entry ?@ "w" parent)
        (let ((before (string-match "\\sw" "@")))
          (modify-syntax-entry ?@ "." parent)
          (list before (string-match "\\sw" "@")) ))
    (set-syntax-table old-table)))

;; Anchored syntax runs retain the last repeated capture, including empty runs.
(let ((case-fold-search nil))
  (mapcar (lambda (row)
            (let ((hit (string-match (car row) (cadr row))))
              (list hit (and hit (match-data t)))))
          '(("\\`\\(\\sw\\|\\s_\\)*\\'" "unsigned_long")
            ("\\`\\(\\sw\\|\\s_\\)*\\'" "")
            ("\\`\\(\\sw\\|\\s_\\)*\\'" "a-b")
            ("\\`\\(?:\\sw\\|\\s_\\)+\\'" "a_9"))))

;; GNU rejects explicit group numbers beginning with zero.
(mapcar (lambda (pattern)
          (condition-case err (string-match pattern "ab")
            (invalid-regexp err)))
        '("\\`\\(?0:\\sw\\)*\\'" "\\`\\(?01:\\sw\\)*\\'"))

;; Captures above GNU's one-byte register limit do not enter match data.
(mapcar (lambda (pattern)
          (let* ((hit (string-match pattern "ab"))
                 (data (and hit (match-data t))))
            (list hit (length data) (last data 2))))
        '("\\`\\(?255:\\sw\\)*\\'" "\\`\\(?256:\\sw\\)*\\'"))

;; Closure slots participate in the same print graph as lists and vectors.
(let ((f (eval '(let ((f nil)) (setq f (lambda () f)) f) t)))
  (list (let ((print-circle t)) (prin1-to-string f))
        (let ((print-circle nil)) (format "%S" f))))

;; A custom non-ASCII case class uses the same down/up/canon/eqv tables
;; for conversion and matching in the current buffer.
(let ((table (make-char-table 'case-table nil)))
  (aset table ?A ?λ)
  (aset table ?λ ?λ)
  (with-case-table table
    (let ((case-fold-search t))
      (list (downcase ?A) (upcase ?λ) (char-equal ?A ?λ)
            (string-match "A" "λ")
            (aref (char-table-extra-slot table 1) ?A)))))

;; GNU 31.1 semantic ports: message quoting, printer policy and ordinary
;; values whose printed name resembles the private unbound marker.
(let ((text-quoting-style 'curve))
  (condition-case err (error "`name': %s" "`value'") (error err)))
(let ((float-output-format "%.2f")
      (print-escape-control-characters t))
  (list (number-to-string 1.25) (prin1-to-string (bool-vector t nil t))))
(let ((cell 'nelisp--unbound-marker)) (symbol-name cell))
;; Against-bug control: after warming VARIABLE's local-cell cache, removal
;; returns its cell to the pool.  Reusing that cell for OTHER must not make a
;; later VARIABLE read observe OTHER's value. Removing either invalidation
;; at `kill-local-variable' or cache refresh after cell reuse makes this row
;; return 991 instead of VARIABLE's default 77.
(let* ((variable (make-symbol "gnu31-cache-recycled"))
       (other (make-symbol "gnu31-cache-recycled-other"))
       (reader (make-byte-code 0 (unibyte-string 8 135) (vector variable) 1))
       (peer (generate-new-buffer " *gnu31-cache-peer*")))
  (unwind-protect
      (with-temp-buffer
        (set-default variable 77)
        (set-default other 88)
        (with-current-buffer peer
          (make-local-variable variable)
          (set variable 22)
          (funcall reader))
        (make-local-variable variable)
        (set variable 11)
        (let ((warm (funcall reader)))
          (kill-local-variable variable)
          (make-local-variable other)
          (set other 991)
          (list warm (funcall reader)
                (buffer-local-value variable (current-buffer)))))
    (when (buffer-live-p peer) (kill-buffer peer))
    (when (boundp variable) (makunbound variable))
    (when (boundp other) (makunbound other))))
(with-temp-buffer
  (insert "abc  def")
  (goto-char 1)
  (list (skip-syntax-forward "w") (skip-syntax-forward "^w")
        (point) (skip-syntax-backward " ") (point)))
(let ((original (current-buffer)) (other (generate-new-buffer " *gs-parity*")))
  (unwind-protect
      (list (catch 'done (save-current-buffer (set-buffer other) (throw 'done 7)))
            (eq original (current-buffer)))
    (kill-buffer other)))
 ;; Literal-only nullary closures preserve heap identity and captured values;
 ;; executable forms and wrong arity still take the ordinary call path.
 (eval '(let ((reader (lambda () [1 "callfloor"])) (events nil))
          (let ((object (funcall reader)))
            (garbage-collect)
            (list ((lambda ())) ((lambda () nil t 17))
                  (funcall (lambda (a &optional b &rest rest) 17) 1)
                  (funcall (lambda (a &optional b &rest rest) 17) 1 2 3 4)
                  (eq object (funcall reader))
                  (let ((captured 23)) (funcall (lambda () captured)))
                  (funcall (lambda () (push 'executed events) 31)) events
                  (let ((empty (lambda () nil)))
                    (condition-case e (funcall empty 1)
                      (wrong-number-of-arguments (list (car e) (nth 2 e)))))))) t)
 ;; Sort skips callbacks for singleton keys and preserves list/vector identity
 ;; according to the GNU 31 keyword and legacy interfaces.
 (list (sort (list 1) :key 12)
       (sort [1] :lessp 12 :key 12)
       (sort (list '(2 a) '(1 b) '(2 c) '(1 d)) :key #'car :reverse t)
       (let* ((items (list 3 1 2)) (result (sort items #'<)))
         (list items result (eq items result)))
       (let* ((items (vector 3 1 2)) (result (sort items :lessp #'<)))
         (list items result (eq items result)))
       (condition-case e
           (sort (list 2 1) (lambda (_a _b) (signal 'arith-error '(sort-predicate))))
         (error e)))
 ;; Native sorting retains values through allocating callbacks, and freezes
 ;; the comparator before the key function can redefine its symbol.
 (list (sort (list 3 1 2) (lambda (a b) (garbage-collect) (< a b)))
       (let ((original (symbol-function '<)))
         (unwind-protect
             (sort (list 3 1 2) :lessp '<
                   :key (lambda (x) (fset '< (lambda (_a _b) nil)) x))
           (fset '< original)))
       (let* ((source (list 3 1 2)) (copy (copy-sequence source)))
         (list (equal source copy) (eq source copy)
               (eq (cdr source) (cdr copy)))))

 ;; Numeric comparison must not round a fixnum through f64 before ordering.
 (let* ((integer (1+ (ash 1 60))) (floating (float (ash 1 60)))
        (result (sort (list integer floating))))
   (list (eq (car result) floating) (eq (cadr result) integer)
         (> integer floating) (value< floating integer)))

 ;; Integration boundaries accept immediate values before inspecting them.
 (condition-case e (eval '(setq :prim-integ-keyword 9)) (error e))
 (condition-case e (sort (list 2 1) 12) (error e))
 (progn
   (defvaralias 'prim-integ-optional-constant 't)
   (eval '(defun prim-integ-optional-formal (&optional prim-integ-optional-constant)
            'body-must-not-run) nil)
   (list (condition-case e (prim-integ-optional-formal) (error e))
         (condition-case e (prim-integ-optional-formal 9) (error e))))

 ;; GNU fns.c:hash_clear preserves the free chain of an already empty table.
 (let ((h (make-hash-table :test 'eq)) out)
   (dolist (key '(a b c)) (puthash key key h))
   (dolist (key '(a b c)) (remhash key h))
   (clrhash h) (puthash 'x 1 h) (puthash 'y 2 h)
   (maphash (lambda (key _value) (setq out (cons key out))) h)
   (nreverse out))

 ;; GNU copy_hash_table makes a mutable copy even inside a test callback.
 (let ((nelisp-shadow-copy-source nil) (nelisp-shadow-copy-result nil))
   (define-hash-table-test 'nelisp-shadow-mutable-copy
     (lambda (a b)
       (setq nelisp-shadow-copy-result (copy-hash-table nelisp-shadow-copy-source))
       (clrhash nelisp-shadow-copy-result)
       (equal a b))
     (lambda (_key) 1))
   (setq nelisp-shadow-copy-source (make-hash-table :test 'nelisp-shadow-mutable-copy))
   (puthash "a" 1 nelisp-shadow-copy-source)
   (list (gethash "b" nelisp-shadow-copy-source)
         (hash-table-count nelisp-shadow-copy-result)
         (hash-table-count nelisp-shadow-copy-source)))

 ;; FX entry representation and binary fixnum arithmetic also have a
 ;; standalone/GNU corpus form; the extended error/marker/bignum cases live
 ;; in nelisp-fxvm-runtime-fixture.el.
 (eval '(progn
         (defun nelisp-shadow-fxvm (v x y)
           (aset v 1 23)
           (list (length v) (aref v 1) (% x y) (logand x y)))
         (nelisp-shadow-fxvm [3 5 7 11] 9 4)
         (nelisp-shadow-fxvm (vector 3 5 7 11) -17 4)) t)

 ;; GNU Frem/Flogand: a bignum divisor and marker operands of each arity.
 (let ((marker (make-marker)) (big (* most-positive-fixnum 8)))
   (with-temp-buffer
     (insert "abcdefghijklmnop")
     (set-marker marker 6)
     (prog1 (list (% 13 big) (logand marker 3) (logand 13 marker)
                  (logand marker) (logand marker 15 3))
       (set-marker marker nil))))

 ;; A selected primitive observes its function cell again on the next call.
 (let ((original (symbol-function 'logand)))
   (unwind-protect
       (list (funcall 'logand 7 3)
             (progn (fset 'logand (lambda (_a _b) 41))
                    (apply 'logand '(7 3))))
     (fset 'logand original)))

 ;; Fixnum argv and declined bignum paths have the same value semantics.
 (list (apply 'logand '(7 3 15))
       (funcall 'logand (ash 1 80) 3)
       (funcall 'length "あい😀x"))


 ;; Lexical interpreter probes: mutation after capture, shadowing and
 ;; single-pair setq in while must retain the same frame semantics.
 (eval '(let ((f (let ((x 10)) (lambda (d) (setq x (+ x d)) x))))
          (garbage-collect) (list (funcall f 1) (funcall f 2))) t)
 (eval '(let ((x 7)) (list (let ((x 11)) (setq x 13) x) x)) t)
 (eval '(let ((i 0) (sum 0))
          (while (< i 12) (setq sum (+ sum i)) (setq i (1+ i)))
          (list i sum)) t)

 ;; Directcall misses retain ordinary primitive and bytecode semantics.
 (let ((identity-bc #[257 "\207" [] 1]))
   (list (funcall 'vector 3 5 7 11)
         (apply 'make-vector '(3 9))
         (funcall 'make-string 3 120)
         (funcall identity-bc 41)
         (apply identity-bc '(42))))
 ;; Anonymous closures: one capturing nothing (VM), one over shared variables.
 (eval '(let ((f (eval '(lambda (n) (let ((i 0) (s 0)) (while (< i n) (setq s (+ s i)) (setq i (1+ i))) s)) t)))
          (list (funcall f 5) (funcall f 5) (funcall f 100))) t)
 (eval '(let* ((x 0) (f nil) (read-x (lambda () x)))
          (setq f (lambda (n) (if (= n 0) x
                               (setq x (1+ x)) (funcall f (1- n)))))
          (funcall f 1) (funcall read-x)
          (list (funcall f 3) (funcall read-x)
                (progn (setq x 20) (funcall f 2)) (funcall read-x))) t)
 ;; Automatic locals preserve defaults and bind-time buffer identity.
 (let ((sym (make-symbol "parity6-auto")))
   (set sym 100)
   (make-variable-buffer-local sym)
   (with-temp-buffer
     (set sym 5)
     (list (local-variable-p sym) (default-value sym)
           (eval `(let ((,sym 6))
                    (list ,sym (default-value ',sym))) nil)
           (symbol-value sym))))
 ;; GNU 31.1 requires OBARRAY, including an explicit nil for the initial one.
 (list (condition-case e (unintern "parity6-absent") (error e))
       (unintern "parity6-absent" nil))

 ;; Interpreter argv primitives reuse the VM bodies and preserve the
 ;; ordinary list entry for noncanonical arrays and numeric type errors.
 (eval '(let ((a (make-vector 4 nil)))
          (aset a (% 13 4) (logand 31 15 7))
          (list (aref a 1) (length a))) t)
 (eval '(list (aref "a日本λ" 2)
              (condition-case e (% 13.0 4) (error e))
              (condition-case e (aref [a b] 2) (error e))) t)

 ;; GNU Emacs 31.1 `format': `#' with %B writes an uppercase "0B" prefix, and
 ;; %b keeps the lowercase one.
 (list (format "%#B" 5) (format "%#b" 5) (format "%B" 5) (format "%#B" -5)
       (format "%#8B" 5) (format "%#-8B|" 5) (format "%#08B" 5)
       (format "%#+B" 5))
 ;; gnu31-sort-copy: a one-argument `sort' returns a sorted COPY for a vector
 ;; as well as for a list, and leaves the original untouched.
 (let* ((v (vector 3 1 2)) (l (list 3 1 2)) (rv (sort v)) (rl (sort l)))
   (list v rv (eq v rv) l rl (eq l rl)))
 ;; Emacs 31.1 `sort' keywords; the (sort SEQ PRED) form stays in place.
 (list (let ((l (list 3 1 2))) (let ((r (sort l :in-place t))) (list r (eq r l))))
       (sort (list "b" "A" "c") :key (function downcase))
       (sort (list 1 3 2) :reverse t)
       (sort (list 1 3 2) :lessp (function >))
       (let ((v (vector 3 1 2))) (list (sort v (function <)) v))
       (let ((v (vector 3 1 2))) (list (sort v :in-place t) v))
       ;; stable, also with :reverse
       (sort (list (cons 1 'a) (cons 0 'b) (cons 1 'c) (cons 0 'd))
             :key (function car))
       (sort (list (cons 1 'a) (cons 0 'b) (cons 1 'c) (cons 0 'd))
             :key (function car) :reverse t)
       (sort (list '(1 2) '(1 1) '(0 9) nil) :lessp (function value<))
       (condition-case e (sort (list 1 2) :bogus 1) (error (car e))))
 ;; `value<', the default `sort' order: nil is the empty list, and vectors
;; compare element-wise with a proper prefix first.
(list (value< nil '(0 9)) (value< '(1) nil) (value< nil 'a)
      (value< [1 2] [1 3]) (value< [1] [1 0]) (value< [1 0] [1]))
;; `signal' with a symbol that has no `error-conditions' raises
 ;; (error "Invalid error symbol" SYM); a non-symbol is a type error.
 (list (condition-case e (signal 'undefined-error-symbol nil) (error e))
       (condition-case e (signal 'undefined-error-symbol (list 1 2)) (error e))
       (condition-case e (signal 'undefined-error-symbol nil)
         (undefined-error-symbol 'own) (error (car e)))
       (condition-case e (signal 'arith-error nil) (error e))
       (condition-case e (signal 'wrong-type-argument (list 'stringp 1))
         (wrong-type-argument e))
       (condition-case e (signal 42 nil) (error (car e))))
 ;; Headless timers return GNU's 10-slot timer vector (timer-shape).  Time
 ;; slots differ per run, so only shape, accessors and errors are compared.
 (let ((timer-shape-tm (run-at-time 100 nil (function ignore) 1 2)))
   (list (type-of timer-shape-tm) (length timer-shape-tm) (timerp timer-shape-tm)
         (timer--function timer-shape-tm) (timer--args timer-shape-tm)
         (timer--repeat-delay timer-shape-tm) (cancel-timer timer-shape-tm)))
 ;; timer-shape: FUNCTION is deferred and runs from a later `sit-for'.
 (let ((hit nil)) (run-at-time 0 nil (lambda (a b) (setq hit (list a b))) 1 2)
   (list hit (progn (sit-for 0.05) hit)))
 (list (timerp (make-vector 10 nil)) (timerp (make-vector 9 nil)) (timerp [1 2]) (timerp nil) (timerp "x")
       (condition-case e (cancel-timer [1 2]) (error e))
       (timerp (run-with-timer 100 nil (function ignore))))
)

;;; nelisp-shadow-differential-cases.el ends here
