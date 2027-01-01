;;; nelisp-native-arithmetic-direct-test.el --- Shared builtin body controls -*- lexical-binding: t; -*-
(require 'nelisp-test-lowered-source)
(require 'ert)
(require 'cl-lib)
;; NELISP_ARITHMETIC_SOURCE loads a mutant source in place of the library.
;; Otherwise require, not load: a second load redefines the provider's
;; functions after the lowering libraries captured them as owners, so every
;; later owner check fails ("source owner changed") when files share one Emacs.
(let ((path (getenv "NELISP_ARITHMETIC_SOURCE")))
  (if path (load path nil t) (require 'nelisp-native-arithmetic-v2)))
(defconst nelisp-arithmetic-direct-test--body
  '(let* ((f (wf_any_float_arith args)))
     (if (= f 2)
         (bf_wrong_type_number_or_marker (wf_first_non_number_or_bignum args))
       (if (= f 1)
           (let* ((sc (alloc-bytes 32 8)))
             (seq (wf_fsum args (shl 1 63) sc) (wf_copy32 out sc)))
         (wf_sum args 0 out)))))
(defconst nelisp-arithmetic-direct-test--builder
  (expand-file-name "../scripts/nelisp-standalone-build.el"
                    (file-name-directory load-file-name)))
(ert-deftest nelisp-arithmetic-direct-reader-table-identity ()
  (let* ((print-length nil) (print-level nil) (print-circle t)
         (print-escape-nonascii t)
         (table (with-temp-buffer
                  (insert-file-contents nelisp-arithmetic-direct-test--builder)
                  (search-forward "(defconst nelisp-standalone--applyfn-dispatch-table")
                  (goto-char (match-beginning 0))
                  ;; `copy-tree': lowering may share a subform, and the
                  ;; hash below prints shared structure.
                  (copy-tree (nelisp-value-layout-lower
                              (eval (nth 2 (read (current-buffer))) t))))))
    (should (equal (caar table) '(:u8 "+")))
    ;; 4bd8c139a: the "+" arm is now a WORD body (fixnum fast path, marker
    ;; normalisation, then the former shared float/sum body); the table grew
    ;; from 107 to 168 rows through later builtin work.  Re-pinned.
    ;; 7d7ba0c02 (hash tables are a heap kind) added the hash-table-p,
    ;; nelisp--hash-{table-p,meta,index,set-index,make} rows and rewrote the
    ;; puthash/gethash/remhash/hash-table-count bodies; 02a1dccef (closures
    ;; are heap kind 23) added nelisp--closure-{p,cons,make}: 168 -> 177 rows.
    ;; 48342b978 (Lisp-defined GNU primitives report as subrs) added the
    ;; nelisp--make-lisp-primitive, nelisp--lisp-primitive-p and
    ;; nelisp--lisp-primitive-name rows: 177 -> 180.  No other row changed.
    ;; The 59ef84778 pin was 180 rows (9f1cd283...).  Before 9ea672d10,
    ;; six rows were added (nelisp--nconc-tail, forward-word, compare-strings,
    ;; copy-sequence, nelisp--md5-bytes, nelisp--unicode-property-ref) and
    ;; twelve rows changed (memq, member, assq, puthash, remhash, make-string,
    ;; concat, nelisp--native-substring, nelisp--casify-fast,
    ;; nelisp--string-width-fast, nelisp--rx-exec, nelisp--exit-process),
    ;; giving 186 rows / 1560dacd... at 9ea672d10^.
    ;; 9ea672d10 added nelisp--sha256-raw and nelisp--pbkdf2-sha256: 186 -> 188.
    ;; No other row changed in that commit.
    ;; Since then, ten rows were added, 188 -> 198: d8e17737c (+3), 83c0f6ea6,
    ;; 81b6dfead, 38c24d2a4, edea29e97, 5f7a60ed8 (+1 each), d8bcf8848 (+2):
    ;; looking-at, match-data, set-match-data and the nelisp--gb-* / --tp-*
    ;; primitives.  Only the nelisp--rx-exec and number-to-string rows changed.
    ;; Since that pin (116a22cf9), eighteen rows were added, 198 -> 216, for
    ;; native routes: 64a75c8e8 JSON (+3), e43cfc4a4 / a312dd5b2 / 6ffa93e13 /
    ;; ed6dbbbf4 / 610470433 / 7854517dd regexp and replacement (+10), 9c53a9951
    ;; var-probe (+1), 24886f5ae list scanning (+2), a58cf9259 split and join
    ;; (+2).  No row was removed.  Only three rows changed: format (2741eacda,
    ;; printer settings need env, and later editing short paths),
    ;; nelisp--native-substring (41a1fa63c, character positions) and
    ;; nelisp--rx-exec (52e25fd1e and later regexp work).
    ;; 2026-12-26: +5 native search, skip-chars and move-column rows,
    ;; then +2 for skip-syntax-forward and -backward, and +4 for
    ;; char-syntax, syntax-class-to-char, syntax-table and nelisp--syntax-after,
    ;; and +14 for the hash step (nelisp--maphash-step), the editing leaves
    ;; (nelisp--gb-edit, -motion, -excursion, nelisp--self-insert-usual,
    ;; nelisp--keymap-modes-off-p) and the hook runners (8): 241.
    ;; Then +24 for the filling entries nelisp--fl-* (nl_fl_w): 265.  No
    ;; other row changed (the hash without them is the previous pin).
    ;; r189 integration: native1 changed concat and the string-as/make/to
    ;; multibyte and unibyte rows (`bf_string_own_word'); the count stays 265.
    ;; +1 for nelisp--forward-word-gated: 266.
    (should (eq (cadar table) :word))
    ;; r190: eaaf9f142 added reverse and delq, 8d6e7246b added string, 45ba669d8
    ;; added six text-property writers: 275.  Changed rows: mod (eaaf9f142,
    ;; 232979727); 3180e8d92 is not in r190a.  381d3f861 gave the five
    ;; editing entries nelisp--fl-* (ids 7-11) their own dispatcher.
    ;; r204 added round: 276.  Changed rows: floor, truncate and ceiling
    ;; (native two-operand path).  No row was removed.
    (should (= (length table) 276))
    (should (equal (secure-hash 'sha256 (prin1-to-string (cdr table)))
                   "ae1cd987357a4d614f968424cc6c67177cc39b5289a944600a556e6a46f100a3"))))
(defun nelisp-arithmetic-direct-test--contains (tree node)
  (or (equal tree node)
      (and (consp tree)
           (or (nelisp-arithmetic-direct-test--contains (car tree) node)
               (nelisp-arithmetic-direct-test--contains (cdr tree) node)))))
(ert-deftest nelisp-arithmetic-direct-shared-body ()
  (let* ((body (nelisp-native-arithmetic-v2-plus-body))
         (source (nelisp-native-arithmetic-v2-direct-source))
         (helper (cadr source)))
    (should (equal body nelisp-arithmetic-direct-test--body))
    (should (equal helper (list 'defun 'nl_native_add_v2_plus '(args out) body)))
    (setcar body 'altered)
    (should (equal (nelisp-native-arithmetic-v2-plus-body)
                   nelisp-arithmetic-direct-test--body))
    (setcar (nth 2 helper) 'altered)
    (should (equal (nth 2 (cadr (nelisp-native-arithmetic-v2-direct-source))) '(args out)))
    (let ((nelisp-native-arithmetic-v2--plus-body '(wf_sum args 1 out))
          (nelisp-native-arithmetic-v2--direct-source '(seq counterfeit)))
      (should (equal (nelisp-native-arithmetic-v2-plus-body)
                     nelisp-arithmetic-direct-test--body))
      (should (equal (cadr (nelisp-native-arithmetic-v2-direct-source))
                     (list 'defun 'nl_native_add_v2_plus '(args out)
                           nelisp-arithmetic-direct-test--body))))
    (let ((saved-plus (copy-tree nelisp-native-arithmetic-v2--plus-body))
          (saved-direct (copy-tree nelisp-native-arithmetic-v2--direct-source))
          (before (nelisp-native-arithmetic-v2-direct-source)))
      (unwind-protect
          (progn (setcar nelisp-native-arithmetic-v2--plus-body 'counterfeit)
                 (setcar nelisp-native-arithmetic-v2--direct-source 'counterfeit)
                 (should (equal before (nelisp-native-arithmetic-v2-direct-source))))
        (setq nelisp-native-arithmetic-v2--plus-body saved-plus
              nelisp-native-arithmetic-v2--direct-source saved-direct)))))
(ert-deftest nelisp-arithmetic-direct-no-dispatcher ()
  (let* ((source (nelisp-native-arithmetic-v2-direct-source))
         (inner (cl-find 'nl_native_add_v2_inner (cdr source) :key #'cadr))
         (bindings (cadr (nth 3 inner))))
    (should (equal (mapcar #'car bindings) '(nil-slot first second tail args result)))
    (should (cl-every (lambda (binding)
                        (equal (cadr binding) '(nl_root_pin_reserve_v2 env token))) bindings))
    (should (nelisp-arithmetic-direct-test--contains inner '(nelisp_cons_construct second nil-slot tail)))
    (should (nelisp-arithmetic-direct-test--contains inner '(nelisp_cons_construct first tail args)))
    (should (nelisp-arithmetic-direct-test--contains inner '(nl_native_add_v2_plus args result)))
    (should-not (string-match-p "wf_bytecode_call_gateway\\|nl_alloc_symbol" (prin1-to-string source)))
    (should-not (cl-find "wf_bytecode_call_gateway" (nelisp-native-arithmetic-v2-direct-runtime-imports)
                         :key (lambda (row) (plist-get row :name)) :test #'equal))))
(ert-deftest nelisp-arithmetic-direct-owner-refusal ()
  (let ((before (nelisp-native-arithmetic-v2-dependency-context)))
    (should (eq (aref before 10) (symbol-function 'nelisp-native-arithmetic-v2-plus-body)))
    (should (equal (aref before 11) nelisp-arithmetic-direct-test--body))
    (cl-letf (((symbol-function 'nelisp-native-arithmetic-v2-plus-body) (lambda () '(altered))))
      (should-error (nelisp-native-arithmetic-v2-direct-source))
      (should-error (nelisp-native-arithmetic-v2-dependency-context)))))
