;;; nelisp-stdlib-test.el --- ERT tests for Phase 1 standard library  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Round-out of the Phase 1 builtin set from docs/03-architecture.org
;; §7.1.  Covers the ~30 host-delegated primitives added in the stdlib
;; pass plus the NeLisp-aware higher-order wrappers (mapcar / mapc /
;; mapconcat / boundp / fboundp / symbol-value).

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'nelisp-eval)

(ert-deftest nelisp-stdlib-default-temporary-file-directory ()
  (let ((choose-directory
         (with-temp-buffer
           (insert-file-contents "scripts/nelisp-stdlib-prelude.el")
           (goto-char (point-min))
           (re-search-forward "^(defun nelisp--default-temporary-file-directory ")
           (goto-char (match-beginning 0))
           (let ((definition (read (current-buffer))))
             (eval (cons 'lambda (cddr definition)) t))))
        (process-environment '("TMPDIR=C:/first" "TMP=C:/second" "TEMP=C:/third")))
    (let ((system-type 'windows-nt))
      (should (equal (funcall choose-directory) "C:/first"))
      (setenv "TMPDIR" nil)
      (should (equal (funcall choose-directory) "C:/second"))
      (setenv "TMP" nil)
      (should (equal (funcall choose-directory) "C:/third"))
      (setenv "TEMP" nil)
      (should (equal (funcall choose-directory) "c:/temp")))
    (let ((system-type 'gnu/linux))
      (setenv "TMP" "C:/unused")
      (setenv "TEMP" "C:/unused")
      (should (equal (funcall choose-directory) "/tmp"))
      (setenv "TMPDIR" "/work/tmp")
      (should (equal (funcall choose-directory) "/work/tmp")))))

;;; List primitives ---------------------------------------------------

(ert-deftest nelisp-stdlib-list-shape-predicates ()
  (should (eq (nelisp-eval '(listp nil)) t))
  (should (eq (nelisp-eval '(listp (list 1 2))) t))
  (should (eq (nelisp-eval '(listp 42)) nil)))

(ert-deftest nelisp-stdlib-functionp-returns-boolean-for-lambda ()
  (should (eq (nelisp-eval '(functionp '(lambda () 1))) t)))

(ert-deftest nelisp-stdlib-length ()
  (should (= (nelisp-eval '(length (list 1 2 3 4))) 4))
  (should (= (nelisp-eval '(length nil)) 0))
  (should (= (nelisp-eval '(length "hello")) 5)))

(ert-deftest nelisp-stdlib-nth-nthcdr ()
  (should (= (nelisp-eval '(nth 2 (list 10 20 30 40))) 30))
  (should (equal (nelisp-eval '(nthcdr 2 (list 10 20 30 40)))
                 '(30 40))))

(ert-deftest nelisp-stdlib-last ()
  (should (equal (nelisp-eval '(last (list 1 2 3))) '(3))))

(ert-deftest nelisp-stdlib-vendor-list-utilities-source-eval ()
  (nelisp--reset)
  (should (equal '(2 3) (nelisp-eval '(last '(1 2 3) 2))))
  (should (equal '(1) (nelisp-eval '(butlast '(1 2 3) 2))))
  (should-error (nelisp-eval '(butlast '(a b c) 1.5)))
  (should-error (nelisp-eval '(nbutlast '(a . tail) 1)))
  (should (eq 'item (nelisp-eval '(last 'item))))
  (should (equal '(t (1))
                 (nelisp-eval
                  '(let ((items (list 1 2 3)))
                     (list (eq (nbutlast items 2) items) items)))))
  (should (equal [1 2]
                 (nelisp-eval
                  '(let* ((v (vector 1 2))
                          (copy (copy-tree (list v) t)))
                     (aset (car copy) 0 99)
                     v))))
  (should (equal '(t (a b))
                 (nelisp-eval
                  '(let* ((items (list 'a 'a 'b))
                          (head items)
                          (result (delete-dups items)))
                     (list (eq head result) items)))))
  (should (equal '(t 102 1 102)
                 (nelisp-eval
                  '(let* ((items (append (number-sequence 1 101) '(1 102 102)))
                          (head items)
                          (result (delete-dups items)))
                     (list (eq head result) (length items)
                           (car result) (car (last result))))))))

(ert-deftest nelisp-stdlib-vendor-list-utilities-standalone-type-check ()
  (let ((binary (expand-file-name (or (getenv "NELISP_BIN") "target/nelisp")
                                  default-directory)))
    (unless (file-executable-p binary)
      (ert-skip "target/nelisp is not built; standalone-reader gate owns it"))
    (with-temp-buffer
      (let ((status (call-process binary nil t nil "--eval"
                                  "(butlast '(a b c) 1.5)")))
        (should-not (= status 0))
        (should (string-match-p "integerp" (buffer-string)))))
    (with-temp-buffer
      (let ((status (call-process binary nil t nil "--eval"
                                  "(let ((items (list 1 2 3))) (list (eq (nbutlast items 2) items) items))")))
        (should (= status 0))
        (should (string-match-p "(t (1))" (buffer-string)))))
    (with-temp-buffer
      (let ((status (call-process binary nil t nil "--eval"
                                  "(let* ((r (record 'foo (vector 1 2))) (c (copy-tree r t))) (aset (aref c 1) 0 99) (list (recordp c) (eq r c) (aref r 1)))")))
        (should (= status 0))
        (should (equal "(t nil [1 2])\n" (buffer-string)))))))

(ert-deftest nelisp-stdlib-vendor-match-string-no-properties-standalone ()
  (let ((binary (expand-file-name (or (getenv "NELISP_BIN") "target/nelisp")
                                  default-directory)))
    (unless (file-executable-p binary)
      (ert-skip "target/nelisp is not built; standalone-reader gate owns it"))
    (with-temp-buffer
      (let ((status (call-process binary nil t nil "--eval"
                                  "(progn (string-match \"\\\\(ab\\\\)\" \"zab\") (match-string-no-properties 1 \"zab\"))")))
        (should (= status 0))
        (should (equal "\"ab\"\n" (buffer-string)))))
    (with-temp-buffer
      (let ((status (call-process binary nil t nil "--eval"
                                  "(progn (string-match \"\\\\(x\\\\)\" \"zab\") (match-string-no-properties 1 \"zab\"))")))
        (should (= status 0))
        (should (equal "nil\n" (buffer-string)))))
    (with-temp-buffer
      (let ((status (call-process binary nil t nil "--eval"
                                  "(with-temp-buffer (insert \"zab\") (goto-char (point-min)) (re-search-forward \"\\\\(ab\\\\)\") (match-string-no-properties 1))")))
        (should (= status 0))
        (should (equal "\"ab\"\n" (buffer-string)))))))

(ert-deftest nelisp-stdlib-reverse ()
  (should (equal (nelisp-eval '(reverse (list 1 2 3))) '(3 2 1))))

(ert-deftest nelisp-stdlib-append ()
  (should (equal (nelisp-eval '(append (list 1 2) (list 3 4)))
                 '(1 2 3 4)))
  (should (equal (nelisp-eval '(append nil (list 1))) '(1))))

(ert-deftest nelisp-stdlib-member-memq ()
  (should (equal (nelisp-eval '(memq 2 (list 1 2 3))) '(2 3)))
  (should (eq    (nelisp-eval '(memq 99 (list 1 2 3))) nil))
  (should (equal (nelisp-eval '(member "b" (list "a" "b" "c")))
                 '("b" "c"))))

(ert-deftest nelisp-stdlib-assq-assoc ()
  (should (equal (nelisp-eval
                  '(assq (quote b)
                         (list (cons (quote a) 1)
                               (cons (quote b) 2))))
                 '(b . 2)))
  (should (equal (nelisp-eval
                  '(assoc "k"
                          (list (cons "j" 1) (cons "k" 2))))
                 '("k" . 2))))

(ert-deftest nelisp-stdlib-member-assoc-fast-path-avoids-equal ()
  "String/symbol/number `member' and `assoc' avoid generic `equal'."
  (let ((old-member (symbol-function 'member))
        (old-assoc (symbol-function 'assoc))
        (old-equal (symbol-function 'equal))
        (equal-calls 0)
        scalar-results
        fallback-result
        scalar-call-count
        fallback-call-count)
    (unwind-protect
        (progn
          ;; `nelisp-stdlib-search.el' is now guarded by `unless
          ;; (fboundp ...)' so standalone native definitions are not
          ;; overwritten during bootstrap.  This test explicitly wants
          ;; the shim implementation to measure its scalar fast paths.
          (fmakunbound 'member)
          (fmakunbound 'assoc)
          (load (expand-file-name "lisp/nelisp-stdlib-search.el"
                                  default-directory)
                nil t)
          (cl-letf (((symbol-function 'equal)
                     (lambda (a b)
                       (setq equal-calls (1+ equal-calls))
                       (funcall old-equal a b))))
            (setq scalar-results
                  (list
                   (member "b" '("a" "b" "c"))
                   (member 'b '(a b c))
                   (member 2 '(1 2 3))
                   (assoc "k" '(("j" . 1) ("k" . 2)))
                   (assoc 'b '((a . 1) (b . 2)))
                   (assoc 2 '((1 . a) (2 . b)))))
            (setq scalar-call-count equal-calls)
            (setq fallback-result
                  (assoc '(k) '(((j) . 1) ((k) . 2))))
            (setq fallback-call-count equal-calls))
          (should (funcall old-equal
                           scalar-results
                           '(("b" "c") (b c) (2 3)
                             ("k" . 2) (b . 2) (2 . b))))
          (should (= scalar-call-count 0))
          (should (funcall old-equal fallback-result '((k) . 2)))
          (should (> fallback-call-count scalar-call-count)))
      (fset 'member old-member)
      (fset 'assoc old-assoc)
      (fset 'equal old-equal))))

;;; Arithmetic --------------------------------------------------------

(ert-deftest nelisp-stdlib-arith-extras ()
  (should (= (nelisp-eval '(1+ 5)) 6))
  (should (= (nelisp-eval '(1- 5)) 4))
  (should (= (nelisp-eval '(mod 10 3)) 1))
  (should (eq (nelisp-eval '(/= 1 2)) t))
  (should (eq (nelisp-eval '(/= 1 1)) nil))
  (should (= (nelisp-eval '(abs -7)) 7))
  (should (= (nelisp-eval '(max 3 1 4 1 5)) 5))
  (should (= (nelisp-eval '(min 3 1 4 1 5)) 1))
  (should (eq (nelisp-eval '(zerop 0)) t))
  (should (eq (nelisp-eval '(zerop 1)) nil))
  (should (eq (nelisp-eval '(booleanp t)) t))
  (should (eq (nelisp-eval '(booleanp 0)) nil))
  (should (eq (nelisp-eval '(fixnump most-positive-fixnum)) t))
  (should (eq (nelisp-eval '(fixnump 2305843009213693952)) nil))
  (should (eq (nelisp-eval '(ignore 1 2)) nil))
  (should (eq (nelisp-eval '(always 1 2)) t)))

(ert-deftest nelisp-stdlib-numeric-predicates ()
  (should (eq (nelisp-eval '(numberp 42)) t))
  (should (eq (nelisp-eval '(numberp "42")) nil))
  (should (eq (nelisp-eval '(integerp 42)) t))
  (should (eq (nelisp-eval '(integerp "42")) nil)))

;;; Equality ----------------------------------------------------------

(ert-deftest nelisp-stdlib-eql-on-integers ()
  "In Phase 1 we only have integers, so eql ~ eq on atoms."
  (should (eq (nelisp-eval '(eql 42 42)) t))
  (should (eq (nelisp-eval '(eql 42 43)) nil)))

(ert-deftest nelisp-stdlib-equal-fast-path-avoids-hash-on-scalars ()
  "Standalone `equal' must not allocate a visited table for scalar cases."
  (let ((old-equal (symbol-function 'equal))
        (old-make-hash-table (symbol-function 'make-hash-table))
        (hash-table-calls 0)
        scalar-results
        list-result
        scalar-call-count
        list-call-count)
    (unwind-protect
        (cl-letf (((symbol-function 'nelisp--ref-eq)
                   (lambda (a b) (eq a b))))
          (load "nelisp-stdlib-equal" nil t)
          (cl-letf (((symbol-function 'make-hash-table)
                     (lambda (&rest args)
                       (setq hash-table-calls (1+ hash-table-calls))
                       (apply old-make-hash-table args))))
            (setq scalar-results
                  (list (equal "abc" (copy-sequence "abc"))
                        (equal 1.0 1.0)
                        (not (equal "abc" "abd"))
                        (not (equal 'a 'b))))
            (setq scalar-call-count hash-table-calls)
            (setq list-result (equal '(1 2) '(1 2)))
            (setq list-call-count hash-table-calls))
          (should (funcall old-equal scalar-results '(t t t t)))
          (should (= scalar-call-count 0))
          (should list-result)
          (should (= list-call-count 1)))
      (fset 'equal old-equal))))

;;; String primitives -------------------------------------------------

(ert-deftest nelisp-stdlib-stringp ()
  (should (eq (nelisp-eval '(stringp "x")) t))
  (should (eq (nelisp-eval '(stringp 42)) nil)))

(ert-deftest nelisp-stdlib-concat ()
  (should (equal (nelisp-eval '(concat "foo" "bar" "baz"))
                 "foobarbaz"))
  (should (equal (nelisp-eval '(concat "" "x")) "x")))

(ert-deftest nelisp-stdlib-substring ()
  (should (equal (nelisp-eval '(substring "hello" 1 4)) "ell"))
  (should (equal (nelisp-eval '(substring "hello" 2)) "llo")))

(ert-deftest nelisp-stdlib-string-compare ()
  (should (eq (nelisp-eval '(string= "abc" "abc")) t))
  (should (eq (nelisp-eval '(string= "abc" "abd")) nil)))

(ert-deftest nelisp-stdlib-string-number-conversions ()
  (should (= (nelisp-eval '(string-to-number "42")) 42))
  (should (equal (nelisp-eval '(number-to-string 42)) "42")))

(ert-deftest nelisp-stdlib-case-conversions ()
  (should (equal (nelisp-eval '(upcase "hello")) "HELLO"))
  (should (equal (nelisp-eval '(downcase "HELLO")) "hello")))

(ert-deftest nelisp-stdlib-format ()
  (should (equal (nelisp-eval '(format "%d" 42)) "42"))
  (should (equal (nelisp-eval '(format "%s=%s" "k" "v")) "k=v"))
  (should (equal (nelisp-eval '(format "(%d,%d)" 1 2)) "(1,2)")))

;;; Symbol primitives -------------------------------------------------

(ert-deftest nelisp-stdlib-intern-and-name ()
  (should (eq (nelisp-eval '(intern "a-fresh-sym")) 'a-fresh-sym))
  (should (equal (nelisp-eval '(symbol-name (quote hello))) "hello")))

(ert-deftest nelisp-stdlib-boundp ()
  "NeLisp `boundp' consults the global table, not the lexical env."
  (nelisp--reset)
  (should (eq (nelisp-eval '(boundp (quote no-such-var))) nil))
  (nelisp-eval '(defvar *bp* 1))
  (should (eq (nelisp-eval '(boundp (quote *bp*))) t))
  ;; Lexical let does not make a var globally boundp.
  (should (eq (nelisp-eval '(let ((lexical 1))
                              (boundp (quote lexical))))
              nil)))

(ert-deftest nelisp-stdlib-fboundp ()
  (nelisp--reset)
  (should (eq (nelisp-eval '(fboundp (quote no-such-fn))) nil))
  (should (eq (nelisp-eval '(fboundp (quote +))) t))
  (nelisp-eval '(defun my-fn () 1))
  (should (eq (nelisp-eval '(fboundp (quote my-fn))) t)))

(ert-deftest nelisp-stdlib-symbol-value ()
  (nelisp--reset)
  (nelisp-eval '(defvar *sv* 123))
  (should (= (nelisp-eval '(symbol-value (quote *sv*))) 123)))

;;; Error plumbing ----------------------------------------------------

(ert-deftest nelisp-stdlib-error-raises ()
  (should (equal
           (nelisp-eval '(condition-case e
                             (error "boom %d" 42)
                           (error (cadr e))))
           "boom 42")))

(ert-deftest nelisp-stdlib-user-error-matches-error ()
  "`user-error' inherits from `error' so a generic handler catches it."
  (should (eq (nelisp-eval '(condition-case e
                                (user-error "nope")
                              (error :got-it)))
              :got-it)))

(ert-deftest nelisp-stdlib-signal-custom ()
  (should (eq (nelisp-eval '(condition-case e
                                (signal (quote arith-error) (list "bad"))
                              (arith-error :caught)))
              :caught)))

;;; Higher-order primitives (NeLisp-aware) ----------------------------

(ert-deftest nelisp-stdlib-mapcar-with-lambda ()
  (should (equal (nelisp-eval
                  '(mapcar (lambda (x) (* x x)) (list 1 2 3)))
                 '(1 4 9))))

(ert-deftest nelisp-stdlib-mapcar-with-host-symbol ()
  (should (equal (nelisp-eval '(mapcar (quote 1+) (list 1 2 3)))
                 '(2 3 4))))

(ert-deftest nelisp-stdlib-mapcar-with-nelisp-defun ()
  "mapcar dispatched to a NeLisp-only defun must resolve via the
NeLisp function table, not host `symbol-function'."
  (nelisp--reset)
  (nelisp-eval '(defun my-square (x) (* x x)))
  (should (equal (nelisp-eval '(mapcar (quote my-square) (list 1 2 3)))
                 '(1 4 9))))

(ert-deftest nelisp-stdlib-nreverse-destructive ()
  "`nreverse' should mutate the list spine like Emacs, avoiding a copy."
  (nelisp--reset)
  (nelisp-eval '(defvar *nr-a* (cons 1 nil)))
  (nelisp-eval '(defvar *nr-b* (cons 2 nil)))
  (nelisp-eval '(defvar *nr-c* (cons 3 nil)))
  (nelisp-eval '(setcdr *nr-a* *nr-b*))
  (nelisp-eval '(setcdr *nr-b* *nr-c*))
  (nelisp-eval '(defvar *nr-r* (nreverse *nr-a*)))
  (should (equal (nelisp-eval '*nr-r*) '(3 2 1)))
  (should (eq (nelisp-eval '(eq *nr-r* *nr-c*)) t))
  (should (eq (nelisp-eval '(eq (cdr *nr-r*) *nr-b*)) t))
  (should (eq (nelisp-eval '(eq (cdr *nr-b*) *nr-a*)) t))
  (should (null (nelisp-eval '(cdr *nr-a*)))))

(ert-deftest nelisp-stdlib-mapc-returns-seq ()
  (nelisp--reset)
  (nelisp-eval '(defvar *acc* 0))
  (should (equal (nelisp-eval
                  '(mapc (lambda (x) (setq *acc* (+ *acc* x)))
                         (list 1 2 3 4)))
                 '(1 2 3 4)))
  (should (= (nelisp-eval '*acc*) 10)))

(ert-deftest nelisp-stdlib-mapconcat-joins ()
  (should (equal (nelisp-eval
                  '(mapconcat (quote upcase) (list "ab" "cd") "-"))
                 "AB-CD"))
  (should (equal (nelisp-eval
                  '(mapconcat (lambda (n) (number-to-string n))
                              (list 1 2 3)
                              ","))
                 "1,2,3")))

(ert-deftest nelisp-stdlib-mapconcat-avoids-reverse-list-buffer ()
  "`mapconcat' should not build a reversed parts list just to join strings."
  (let ((old-nreverse (symbol-function 'nreverse))
        (nreverse-calls 0)
        result)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'nreverse)
                     (lambda (&rest args)
                       (setq nreverse-calls (1+ nreverse-calls))
                       (apply old-nreverse args))))
            (setq result
                  (nelisp--builtin-mapconcat
                   'number-to-string '(1 2 3) ",")))
          (should (equal result "1,2,3"))
          (should (= nreverse-calls 0)))
      (fset 'nreverse old-nreverse))))

(ert-deftest nelisp-stdlib-mapconcat-file-impl-avoids-reverse-list-buffer ()
  "The stdlib file implementation should stream like the evaluator builtin."
  (let ((old-mapconcat (symbol-function 'mapconcat))
        (old-nreverse (symbol-function 'nreverse))
        (nreverse-calls 0)
        result)
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "lisp/nelisp-stdlib-plist-str.el"
                               default-directory))
            (goto-char (point-min))
            (search-forward "(defun mapconcat")
            (goto-char (match-beginning 0))
            (eval (read (current-buffer)) t))
          (cl-letf (((symbol-function 'nreverse)
                     (lambda (&rest args)
                       (setq nreverse-calls (1+ nreverse-calls))
                       (apply old-nreverse args))))
            (setq result (mapconcat #'identity '("a" "b" "c") ":")))
          (should (equal result "a:b:c"))
          (should (= nreverse-calls 0)))
      (fset 'mapconcat old-mapconcat)
      (fset 'nreverse old-nreverse))))

(ert-deftest nelisp-stdlib-maphash-with-nelisp-closure ()
  "maphash must route FN through `nelisp--apply' so NeLisp closures
and NeLisp-only defuns see (KEY VALUE) — not the raw host callee."
  (nelisp--reset)
  (nelisp-eval '(defvar *seen* nil))
  (nelisp-eval
   '(let ((h (make-hash-table :test (quote equal))))
      (puthash "a" 1 h)
      (puthash "b" 2 h)
      (maphash (lambda (k v) (setq *seen* (cons (cons k v) *seen*))) h)))
  (let ((seen (nelisp-eval '*seen*)))
    (should (equal 2 (length seen)))
    (should (equal 3 (+ (cdr (assoc "a" seen))
                        (cdr (assoc "b" seen)))))))

(ert-deftest nelisp-stdlib-maphash-with-nelisp-defun ()
  "maphash via a quoted symbol must resolve through
`nelisp--functions', reaching a NeLisp-only defun."
  (nelisp--reset)
  (nelisp-eval '(defvar *tot* 0))
  (nelisp-eval '(defun my-sum-kv (_k v) (setq *tot* (+ *tot* v))))
  (nelisp-eval
   '(let ((h (make-hash-table)))
      (puthash (quote x) 10 h)
      (puthash (quote y) 20 h)
      (maphash (quote my-sum-kv) h)))
  (should (= 30 (nelisp-eval '*tot*))))

;;; New primitives added in Phase 5-A.0 --------------------------------

(ert-deftest nelisp-stdlib-car-safe ()
  (should (eq (nelisp-eval '(car-safe (list))) nil))
  (should (eq (nelisp-eval '(car-safe 7)) nil))
  (should (= 1 (nelisp-eval '(car-safe (list 1 2))))))

(ert-deftest nelisp-stdlib-caddr-cdddr ()
  (should (= 3 (nelisp-eval '(caddr (list 1 2 3 4)))))
  (should (equal '(4 5) (nelisp-eval '(cdddr (list 1 2 3 4 5))))))

(ert-deftest nelisp-stdlib-plist-get-put ()
  (should (= 2 (nelisp-eval '(plist-get (list :a 1 :b 2) :b))))
  (should (equal '(:a 9)
                 (nelisp-eval '(plist-put (list :a 1) :a 9)))))

(ert-deftest nelisp-stdlib-plist-get-put-direct-path ()
  "`plist-get' and `plist-put' avoid the `plist-member' helper on hot paths."
  (let ((old-plist-get (symbol-function 'plist-get))
        (old-plist-put (symbol-function 'plist-put))
        (old-plist-member (symbol-function 'plist-member))
        (member-calls 0)
        got
        updated
        appended)
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "lisp/nelisp-stdlib-plist-str.el"
                               default-directory))
            (goto-char (point-min))
            (dotimes (_ 3)
              (eval (read (current-buffer)) t)))
          (cl-letf (((symbol-function 'plist-member)
                     (lambda (&rest args)
                       (setq member-calls (1+ member-calls))
                       (apply old-plist-member args))))
            (setq got (plist-get '(:a 1 :b 2) :b))
            (setq updated (plist-put (list :a 1 :b 2) :b 9))
            (setq appended (plist-put (list :a 1) :b 2)))
          (should (= got 2))
          (should (equal updated '(:a 1 :b 9)))
          (should (equal appended '(:a 1 :b 2)))
          (should (= member-calls 0)))
      (fset 'plist-get old-plist-get)
      (fset 'plist-put old-plist-put)
      (fset 'plist-member old-plist-member))))

(ert-deftest nelisp-stdlib-vector-ops ()
  (should (equal [1 2 3] (nelisp-eval '(vector 1 2 3))))
  (should (equal [0 0 0] (nelisp-eval '(make-vector 3 0)))))

(ert-deftest nelisp-stdlib-printer-avoids-reverse-list-buffer ()
  "`prin1-to-string' printer helpers should not allocate reversed parts lists."
  (let* ((printer-forms
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "lisp/nelisp-stdlib-prn.el"
                               default-directory))
            (goto-char (point-min))
            (let ((done nil)
                  forms)
              (while (not done)
                (condition-case nil
                    (let ((form (read (current-buffer))))
                      (when (and (consp form)
                                 (eq (car form) 'defun)
                                 (string-prefix-p "nelisp--prn-"
                                                  (symbol-name (cadr form))))
                        (push form forms)))
                  (end-of-file
                   (setq done t))))
              (nreverse forms))))
         (symbols (append (mapcar #'cadr printer-forms)
                          '(prin1-to-string prin1 terpri)))
         (saved (mapcar (lambda (sym)
                          (cons sym
                                (and (fboundp sym)
                                     (symbol-function sym))))
                        symbols))
         (old-nreverse (symbol-function 'nreverse))
         (nreverse-calls 0)
         got)
    (unwind-protect
        (progn
          (dolist (form printer-forms)
            (eval form t))
          (cl-letf (((symbol-function 'nreverse)
                     (lambda (&rest args)
                       (setq nreverse-calls (1+ nreverse-calls))
                       (apply old-nreverse args))))
            (setq got
                  (list
                   (nelisp--prn-string-escaped "a\"b\\c\n")
                   (nelisp--prn-list-body '(1 "x" . y) t)
                   (nelisp--prn-vector [1 "x"] t)
                   (nelisp--prn-to-string '(quote abc) t))))
          (should (equal got
                         ;; A newline passes through VERBATIM: Emacs `prin1'
                         ;; escapes only `"' and `\\', measured on 30.1.  This
                         ;; expected "a\\\"b\\\\c\\n", which is what the printer
                         ;; produced before it was brought in line -- and the
                         ;; test asserting the old behaviour is how the change
                         ;; announced itself.
                         '("a\\\"b\\\\c\n"
                           "1 \"x\" . y"
                           "[1 \"x\"]"
                           "'abc")))
          (should (= nreverse-calls 0)))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry))
            (fmakunbound (car entry)))))
      (fset 'nreverse old-nreverse))))

(ert-deftest nelisp-stdlib-printer-bounds-concat-calls ()
  "`prin1-to-string' should not grow aggregate output by repeated concat."
  (let* ((symbols '(nelisp--prn-string-escaped
                    nelisp--prn-chunks-add
                    nelisp--prn-chunks-string
                    nelisp--prn-float
                    nelisp--prn-reader-macro-abbrev
                    nelisp--prn-list-body
                    nelisp--prn-vector
                    nelisp--prn-record
                    nelisp--prn-to-string
                    prin1-to-string))
         (saved (mapcar (lambda (sym)
                          (cons sym
                                (and (fboundp sym)
                                     (symbol-function sym))))
                        symbols))
         source
         long-list
         got)
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "lisp/nelisp-stdlib-prn.el"
                               default-directory))
            (setq source (buffer-string))
            (goto-char (point-min))
            (let ((done nil))
              (while (not done)
                (condition-case nil
                    (let ((form (read (current-buffer))))
                      (when (and (consp form)
                                 (eq (car form) 'defun)
                                 (memq (cadr form) symbols))
                        (eval form t)))
                  (end-of-file
                   (setq done t))))))
          (dotimes (i 40)
            (setq long-list (cons i long-list)))
          (setq long-list (reverse long-list))
          (setq got
                (list
                 (prin1-to-string long-list)
                 (prin1-to-string [1 2 3 4 5 6 7 8])
                 (prin1-to-string "abcdefghijklmnopqrstuvwxyz")))
          (should (equal (car got)
                         "(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39)"))
          (should (equal (cadr got) "[1 2 3 4 5 6 7 8]"))
          (should (equal (caddr got) "\"abcdefghijklmnopqrstuvwxyz\""))
          (should-not (string-match-p "(setq out (concat out" source))
          (should (string-match-p "nelisp--prn-chunks-add" source)))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry))
            (fmakunbound (car entry))))))))

(defun nelisp-stdlib-test--load-printer-defuns ()
  "Evaluate the printer `defun's of lisp/nelisp-stdlib-prn.el in this Emacs.
Only the `nelisp--prn-*' helpers and `prin1-to-string' are taken: `prin1'
and `terpri' write to the standalone's stdout primitive and, being C subrs
here, would make native-comp install trampolines for definitions that
cannot run on the host.  Return an alist of (SYMBOL . PREVIOUS-DEFINITION-
OR-NIL) so the caller can restore the host's own definitions afterwards."
  (let ((forms nil))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "lisp/nelisp-stdlib-prn.el" default-directory))
      (goto-char (point-min))
      (let ((done nil))
        (while (not done)
          (condition-case nil
              (let ((form (read (current-buffer))))
                (when (and (consp form) (eq (car form) 'defun)
                           (or (eq (cadr form) 'prin1-to-string)
                               (string-prefix-p "nelisp--prn-"
                                                (symbol-name (cadr form)))))
                  (push form forms)))
            (end-of-file (setq done t))))))
    (setq forms (nreverse forms))
    (let ((saved (mapcar (lambda (form)
                           (cons (cadr form)
                                 (and (fboundp (cadr form))
                                      (symbol-function (cadr form)))))
                         forms)))
      (dolist (form forms)
        (eval form t))
      saved)))

(defun nelisp-stdlib-test--restore-defuns (saved)
  (dolist (entry saved)
    (if (cdr entry)
        (fset (car entry) (cdr entry))
      (when (fboundp (car entry))
        (fmakunbound (car entry))))))

(ert-deftest nelisp-stdlib-printer-large-flat-structure-iterates-spine ()
  "`prin1-to-string' walks 100k elements (~700 KB of output) with a loop.
The consumer report of 2026-09-05 (nelisp-llm) serialised a checkpoint
plist of ~155k floats; the death it saw was a collector defect, but the
printer's own contract is what this pins: one eval level per NESTING level,
never per element.  Under `max-lisp-eval-depth' 400 a printer that recursed
along the spine would signal `excessive-lisp-nesting' long before element
400; the real one prints all 100 000 and the text reads back `equal'.
Both shapes the consumer writes are covered -- a flat list and a plist of
float vectors (a tensor dump)."
  (let ((saved (nelisp-stdlib-test--load-printer-defuns)))
    (unwind-protect
        (let* ((n 100000)
               (flat (let ((l nil) (i n))
                       (while (> i 0)
                         (setq i (1- i))
                         (setq l (cons (+ 100000 i) l)))
                       l))
               (tensors (let ((acc nil) (k 0))
                          (while (< k 50)
                            (let ((v (make-vector 2000 0.0)) (i 0))
                              (while (< i 2000)
                                (aset v i (* 0.0703125
                                             (- (mod (+ (* (1+ i) 11) k) 113) 56)))
                                (setq i (1+ i)))
                              (setq acc (cons (list :w (list 40 50) :data v) acc)))
                            (setq k (1+ k)))
                          (list :format "nl-llm-ckpt-v1" :step 23 :blocks acc)))
               (flat-text nil)
               (tensor-text nil))
          (let ((max-lisp-eval-depth 400)
                (print-length nil)
                (print-level nil))
            (setq flat-text (prin1-to-string flat))
            (setq tensor-text (prin1-to-string tensors)))
          ;; "(" + 100000 six-digit integers + 99999 spaces + ")"
          (should (= (length flat-text) (+ (* 7 n) 1)))
          (should (equal (car (read-from-string flat-text)) flat))
          ;; 100 000 floats of ~8-9 characters: comfortably past 700 KB.
          (should (> (length tensor-text) 700000))
          (should (equal (car (read-from-string tensor-text)) tensors)))
      (nelisp-stdlib-test--restore-defuns saved))))

(ert-deftest nelisp-stdlib-printer-deep-nesting-exact-and-guarded ()
  "A deep nest prints exactly; a nest past the eval budget signals, not dies.
Depth is the one axis the printer does recurse on (that is what
`print-level' bounds), so two things are pinned: 200 levels print as 200
\"(\" + nil + 200 \")\" and `print-level' 3 caps a deeper nest exactly as
Emacs does (\"(((...)))\"), and a 100 000-level nest under the default
eval budget surfaces the host's `excessive-lisp-nesting' as an ordinary
error -- no `condition-case' inside the printer may swallow it into a
truncated string, and nothing may loop forever.  The standalone twin is
tools/print-large-sexp-smoke.el, whose depth guard is `rec_max'
(tools/recursion-guard-smoke.el)."
  (let ((saved (nelisp-stdlib-test--load-printer-defuns)))
    (unwind-protect
        (cl-flet ((nest (depth)
                    (let ((x nil) (i 0))
                      (while (< i depth)
                        (setq x (list x))
                        (setq i (1+ i)))
                      x)))
          ;; Interpreted, each nesting level costs the host several eval
          ;; levels (200 levels overran the default 1600 budget when this
          ;; was first run), so the exact case gets a budget that a
          ;; per-level recursion fits in and a per-ELEMENT one would not.
          (let ((print-length nil) (print-level nil)
                (max-lisp-eval-depth 20000))
            (should (equal (prin1-to-string (nest 200))
                           (concat (make-string 200 ?\() "nil"
                                   (make-string 200 ?\))))))
          (let ((print-level 3) (print-length nil))
            (should (equal (prin1-to-string (nest 4)) "(((...)))")))
          (let ((print-length nil) (print-level nil)
                (max-lisp-eval-depth 1600))
            (let ((err (should-error (prin1-to-string (nest 100000)))))
              (should (memq (car err) '(excessive-lisp-nesting error))))))
      (nelisp-stdlib-test--restore-defuns saved))))

(ert-deftest nelisp-stdlib-printer-float-format-and-no-string-search-surgery ()
  "`nelisp--prn-float' is a direct `number-to-string' passthrough (Doc 159
SS15) -- `number-to-string' on a float has been a real shortest-round-trip
printer matching Emacs's exact spelling since Doc 159 SS10, so the
`string-search'-based trailing-zero-trim/`.0'-append pass this function
used to run on top of it was redundant, AND (measured, not assumed)
roughly 200x the cost of the single native call it wrapped -- `string-
search' has no native form in the standalone runtime, so its cost is
the interpreted prelude's, not `number-to-string''s.  This pins both the
exact-spelling contract and a guard against the surgery (or anything
shaped like it) coming back."
  (let* ((symbols '(nelisp--prn-float))
         (saved (mapcar (lambda (sym)
                          (cons sym
                                (and (fboundp sym)
                                     (symbol-function sym))))
                        symbols))
         source)
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents
             (expand-file-name "lisp/nelisp-stdlib-prn.el"
                               default-directory))
            (setq source (buffer-string))
            (goto-char (point-min))
            (let ((done nil))
              (while (not done)
                (condition-case nil
                    (let ((form (read (current-buffer))))
                      (when (and (consp form)
                                 (eq (car form) 'defun)
                                 (memq (cadr form) symbols))
                        (eval form t)))
                  (end-of-file
                   (setq done t))))))
          ;; These are the stable Emacs spellings `number-to-string' must
          ;; keep producing for this passthrough to stay correct.
          (should (equal (nelisp--prn-float 5.0) "5.0"))
          (should (equal (nelisp--prn-float 1.23) "1.23"))
          (should (equal (nelisp--prn-float -0.0) "-0.0"))
          (should (equal (nelisp--prn-float 0.1) "0.1"))
          (should (equal (nelisp--prn-float 1e20) "1e+20"))
          (should (equal (nelisp--prn-float 1e-20) "1e-20"))
          (should (equal (nelisp--prn-float (/ 1.0 0.0)) "1.0e+INF"))
          (should (equal (nelisp--prn-float (/ -1.0 0.0)) "-1.0e+INF"))
          ;; The sign bit of NaN is host/platform-specific (for example,
          ;; Linux prints `-0.0e+NaN' while macOS prints `0.0e+NaN').
          (should (equal (nelisp--prn-float (/ 0.0 0.0))
                         (number-to-string (/ 0.0 0.0))))
          ;; `nelisp--prn-float' is exactly `number-to-string' now -- no
          ;; second interpreted pass over the result.
          (should (equal (nelisp--prn-float 3.0)
                         (number-to-string 3.0)))
          (should (equal (nelisp--prn-float (/ 1.0 3.0))
                         (number-to-string (/ 1.0 3.0))))
          ;; Regression guard: the slow surgery this replaced searched the
          ;; printed string for `.'/`e' with `string-search' and trimmed
          ;; trailing zeros by hand -- neither should reappear in
          ;; `nelisp--prn-float's body.
          (should-not (string-match-p "(string-search" source)))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry))
            (fmakunbound (car entry))))))))

(ert-deftest nelisp-stdlib-bit-arithmetic ()
  (should (= 4 (nelisp-eval '(ash 1 2))))
  (should (= 1 (nelisp-eval '(logand 3 5))))
  (should (= 7 (nelisp-eval '(logior 3 5)))))

(ert-deftest nelisp-stdlib-float-primitive ()
  (should (equal 3.0 (nelisp-eval '(float 3)))))

(ert-deftest nelisp-stdlib-message-returns-string ()
  "`message' is delegated to host and must return the formatted string."
  (should (equal "hi 1" (nelisp-eval '(message "hi %d" 1)))))

;;; funcall / apply interaction with new primitives -------------------

(ert-deftest nelisp-stdlib-funcall-on-symbol ()
  (nelisp--reset)
  (should (= (nelisp-eval '(funcall (quote +) 1 2 3)) 6)))

(ert-deftest nelisp-stdlib-apply-on-symbol ()
  (nelisp--reset)
  (should (= (nelisp-eval '(apply (quote +) 1 2 (list 3 4))) 10)))

;;; Phase 5-B.0 — sequence / string / terminal / timer primitives -----

(ert-deftest nelisp-stdlib-copy-sequence-string ()
  (let ((orig "abc"))
    (should (equal (nelisp-eval (list 'copy-sequence orig)) "abc"))
    (should-not (eq (nelisp-eval (list 'copy-sequence orig)) orig))))

(ert-deftest nelisp-stdlib-copy-sequence-list ()
  (let ((orig '(1 2 3)))
    (should (equal (nelisp-eval (list 'copy-sequence (list 'quote orig)))
                   '(1 2 3)))
    (should-not (eq (nelisp-eval (list 'copy-sequence (list 'quote orig)))
                    orig))))

(ert-deftest nelisp-stdlib-elt-string-and-list ()
  (should (= ?b (nelisp-eval '(elt "abc" 1))))
  (should (= 20 (nelisp-eval '(elt (list 10 20 30) 1)))))

(ert-deftest nelisp-stdlib-nconc-merges-lists ()
  (should (equal '(1 2 3 4)
                 (nelisp-eval '(nconc (list 1 2) (list 3 4))))))

(ert-deftest nelisp-stdlib-delq-removes-eq ()
  (should (equal '(1 3)
                 (nelisp-eval '(delq 2 (list 1 2 3))))))

(ert-deftest nelisp-stdlib-string-search-matches ()
  (should (= 3 (nelisp-eval '(string-search "lo" "hello world"))))
  (should (null (nelisp-eval '(string-search "xyz" "hello")))))

(ert-deftest nelisp-stdlib-split-string-default ()
  (should (equal '("foo" "bar" "baz")
                 (nelisp-eval '(split-string "foo bar baz")))))

(ert-deftest nelisp-stdlib-split-string-with-separator ()
  (should (equal '("a" "b" "c")
                 (nelisp-eval '(split-string "a,b,c" ",")))))

(ert-deftest nelisp-stdlib-frame-width-height-return-positive ()
  "Host `frame-width' / `frame-height' delegated unchanged."
  (let ((w (nelisp-eval '(frame-width)))
        (h (nelisp-eval '(frame-height))))
    (should (integerp w))
    (should (integerp h))
    (should (>= w 1))
    (should (>= h 1))))

(ert-deftest nelisp-stdlib-send-string-to-terminal-returns-nil ()
  "`send-string-to-terminal' is registered — we do not assert output
here (batch tty differs by platform); only that the primitive is
resolvable and completes without error returning nil."
  (should (null (nelisp-eval '(send-string-to-terminal "")))))

(ert-deftest nelisp-stdlib-run-at-time-registered ()
  "`run-at-time' is in the primitive table.  We schedule a trivial
timer and immediately cancel it via host `cancel-timer' (called
from ERT, not NeLisp) to avoid leaking a real timer into the test
suite."
  (skip-unless (fboundp 'alloc-bytes))
  (let ((timer (nelisp-eval
                '(run-at-time 3600 nil (lambda () (ignore))))))
    (should (timerp timer))
    (cancel-timer timer)))

;;; Phase 5-C.0 primitive smoke tests ------------------------------

(ert-deftest nelisp-stdlib-phase5c-make-process-and-exit ()
  "NeLisp can spawn a host subprocess and observe its exit code.
The whole lifecycle runs inside a single `nelisp-eval' form so the
process object stays within NeLisp and does not escape as a
non-self-evaluating literal."
  (let ((exit-code
         (nelisp-eval
          '(let ((p (make-process :name "t" :command '("true")
                                  :connection-type 'pipe)))
             (while (process-live-p p)
               (accept-process-output p 0.05))
             (let ((code (process-exit-status p)))
               (delete-process p)
               code)))))
    (should (= 0 exit-code))))

(ert-deftest nelisp-stdlib-phase5c-process-name-and-command ()
  (let ((result
         (nelisp-eval
          '(let ((p (make-process :name "named"
                                  :command '("true"))))
             (let ((n (process-name p))
                   (c (process-command p)))
               (while (process-live-p p)
                 (accept-process-output p 0.05))
               (delete-process p)
               (list n c))))))
    (should (equal "named" (nth 0 result)))
    (should (equal '("true") (nth 1 result)))))

(ert-deftest nelisp-stdlib-phase5c-process-send-string-resolvable ()
  "`process-send-string' / `process-send-eof' / `accept-process-output'
are callable primitives.  A full integration round-trip (pipe +
buffer capture) is deferred to §3.1 where the NeLisp process
wrapper bridges host buffers properly."
  (should (nelisp-eval '(fboundp 'process-send-string)))
  (should (nelisp-eval '(fboundp 'process-send-eof)))
  (should (nelisp-eval '(fboundp 'accept-process-output))))

(ert-deftest nelisp-stdlib-phase5c-process-status-primitive ()
  (let ((status
         (nelisp-eval
          '(let ((p (make-process :name "s" :command '("true"))))
             (let ((st (process-status p)))
               (while (process-live-p p)
                 (accept-process-output p 0.05))
               (delete-process p)
               st)))))
    (should (memq status '(run open stop exit closed)))))

(ert-deftest nelisp-stdlib-phase5c-process-buffer ()
  "`process-buffer' primitive is resolvable.
Full host-buffer <-> process integration is covered by §3.1."
  (should (nelisp-eval '(fboundp 'process-buffer))))

(ert-deftest nelisp-stdlib-phase5c-set-process-sentinel-filter ()
  "`set-process-sentinel' / `set-process-filter' accept host callbacks.
NeLisp closures as sentinels would fail at host-side funcall (the
process layer §3.1 supplies a thin wrapper for that); here we only
verify primitive resolvability + that a host `#'ignore' callback
installs cleanly."
  (let ((ok
         (nelisp-eval
          '(let ((p (make-process :name "sf" :command '("true"))))
             (set-process-sentinel p #'ignore)
             (set-process-filter p #'ignore)
             (while (process-live-p p)
               (accept-process-output p 0.05))
             (delete-process p)
             t))))
    (should ok)))

(ert-deftest nelisp-stdlib-phase5c-file-ops ()
  "file-exists-p / file-directory-p / file-attributes / delete-file /
rename-file round-trip on a temp file."
  (let* ((tmp (make-temp-file "nl5c-"))
         (renamed (concat tmp ".r")))
    (unwind-protect
        (progn
          (should (nelisp-eval `(file-exists-p ,tmp)))
          (should-not (nelisp-eval `(file-directory-p ,tmp)))
          (let ((attrs (nelisp-eval `(file-attributes ,tmp))))
            (should (consp attrs)))
          (nelisp-eval `(rename-file ,tmp ,renamed))
          (should (nelisp-eval `(file-exists-p ,renamed)))
          (should-not (nelisp-eval `(file-exists-p ,tmp))))
      (ignore-errors (delete-file renamed))
      (ignore-errors (delete-file tmp)))
    (should-not (file-exists-p renamed))))

(ert-deftest nelisp-stdlib-phase5c-point-primitives-on-host-buffer ()
  "goto-char / point / point-min / point-max work on host buffer."
  (with-temp-buffer
    (insert "abc")
    (should (= 4 (nelisp-eval '(point))))
    (should (= 1 (nelisp-eval '(point-min))))
    (should (= 4 (nelisp-eval '(point-max))))
    (nelisp-eval '(goto-char 2))
    (should (= 2 (nelisp-eval '(point))))))

(ert-deftest nelisp-stdlib-phase5c-buffer-substring-no-properties ()
  (with-temp-buffer
    (insert (propertize "hello" 'face 'bold))
    (should (equal "hell"
                   (nelisp-eval '(buffer-substring-no-properties 1 5))))))

(ert-deftest nelisp-stdlib-phase5c-re-search-forward ()
  (with-temp-buffer
    (insert "zzz target xxx")
    (goto-char (point-min))
    (should (nelisp-eval '(re-search-forward "target" nil t)))))

(ert-deftest nelisp-stdlib-phase5c-assq-delete-all ()
  (should (equal '((b . 2) (c . 3))
                 (nelisp-eval '(assq-delete-all 'a
                                                 '((a . 1) (b . 2)
                                                   (c . 3) (a . 4))))))
  (should (equal nil
                 (nelisp-eval '(assq-delete-all 'x nil)))))

(ert-deftest nelisp-stdlib-vendor-association-functions ()
  (should-not (nelisp-eval
               '(assoc-default 'missing '((key . value)) nil 'fallback)))
  (should (equal 'first
                 (nelisp-eval
                  '(assoc-default 11 '((1 . first) (11 . second))
                                  (lambda (a b) (= (% a 10) (% b 10)))))))
  (let ((result
         (nelisp-eval
          '(let ((alist (list (cons 'y 2) (cons 'x 1) (cons 'z 3))))
             (let ((filtered (assq-delete-all 'x alist)))
               (list filtered alist))))))
    (should (equal '(((y . 2) (z . 3)) ((y . 2) (z . 3))) result)))
  (should-error (nelisp-eval '(assoc-default 'x 1)))
  (should-error (nelisp-eval '(assoc-delete-all 'x 1)))
  (should-error (nelisp-eval '(assq-delete-all 'x 1))))

(ert-deftest nelisp-stdlib-vendor-conditional-binding-macros ()
  (require 'nelisp)
  (should (= 7 (nelisp-eval
                '(if-let* ((x 2) (y (+ x 3))) (+ x y) 'missing))))
  (should (= 0 (nelisp-eval '(if-let (x 0) x 'missing))))
  (should (= 3 (nelisp-eval '(when-let (x 2) (+ x 1)))))
  (should (= 5 (nelisp-eval '(and-let* ((x 2) (y (+ x 3)))))))
  (should (= 0 (nelisp-eval '(when-let* ((x 0)) x))))
  (should-error
   (nelisp-eval '(while-let ((x 1)) (throw 'while-let--done 'caught)))
   :type 'no-catch)
  (should-error (nelisp-eval '(if-let* ((x 1 2)) x)) :type 'error))

(ert-deftest nelisp-stdlib-vendor-string-helpers ()
  (should (equal "hello"
                 (nelisp-eval '(string-trim "xxhello yy" "x+" " y+"))))
  (should (equal "hello yy"
                 (nelisp-eval '(string-trim-left "xxhello yy" "x+"))))
  (should (equal "xxhello"
                 (nelisp-eval '(string-trim-right "xxhello yy" " y+"))))
  (should (eq t (nelisp-eval '(string-prefix-p "AB" "abcd" t))))
  (should (eq t (nelisp-eval '(string-suffix-p "CD" "abcd" t)))))

(ert-deftest nelisp-stdlib-phase5c-make-network-process-registered ()
  "`make-network-process' is a host subr in the primitive table.
We do not create a live socket here; only verify the symbol resolves."
  (should (subrp (indirect-function 'make-network-process)))
  (should (nelisp-eval '(fboundp 'make-network-process))))

;;; Phase 5-D.0 primitive smoke tests -------------------------------

(ert-deftest nelisp-stdlib-phase5d-float-time-monotonic ()
  "`float-time' returns a positive number and is non-decreasing."
  (let ((t1 (nelisp-eval '(float-time)))
        (t2 (nelisp-eval '(float-time))))
    (should (numberp t1))
    (should (> t1 0))
    (should (<= t1 t2))))

(ert-deftest nelisp-stdlib-phase5d-truncate-integer-floor ()
  (should (= 3 (nelisp-eval '(truncate 3.7))))
  (should (= -3 (nelisp-eval '(truncate -3.7))))
  (should (= 0 (nelisp-eval '(truncate 0.9)))))

(ert-deftest nelisp-stdlib-phase5d-truncate-divisor ()
  (should (= 2 (nelisp-eval '(truncate 7 3))))
  (should (= -2 (nelisp-eval '(truncate -7 3)))))

(ert-deftest nelisp-stdlib-phase5d-random-in-range ()
  "`random' with a positive N returns an integer in [0, N)."
  (let ((r (nelisp-eval '(random 1000))))
    (should (integerp r))
    (should (<= 0 r))
    (should (< r 1000))))

(ert-deftest nelisp-stdlib-phase5d-format-time-string-shape ()
  "`format-time-string' with a simple fmt returns a non-empty string."
  (let ((s (nelisp-eval '(format-time-string "%H:%M:%S"))))
    (should (stringp s))
    (should (string-match-p "\\`[0-9]\\{2\\}:[0-9]\\{2\\}:[0-9]\\{2\\}\\'"
                            s))))

;; Segment F item 1: `format-time-string' was a stub that always answered
;; "1970-01-01"; `decode-time'/`encode-time' were void.  `nelisp-eval'
;; (the host-side interpreter above) forwards `format-time-string' to
;; real host Emacs directly (see `src/nelisp-eval.el''s passthrough
;; list) and does not know `decode-time'/`encode-time'/
;; `current-time-string' at all, so it cannot exercise the prelude fix
;; either way -- these tests instead run the built standalone binary
;; the same way `test/doc22-prelude-backport-tests.el' does, which is
;; the only path that actually loads
;; `scripts/nelisp-stdlib-prelude.el''s new definitions.  Fixed points
;; are chosen to force the Hinnant civil-calendar routine through a
;; leap day, the 1999/2000 year boundary and a pre-2000 date; every one
;; is verified byte for byte against Emacs 31.1 (see this segment's
;; commit message and final report for the host-side comparison).
(defun nelisp-stdlib-segf--standalone-eval (expression)
  "Evaluate EXPRESSION with the built standalone reader; return its
printed output (`prin1'-style, as `--eval' emits it), trimmed."
  (let ((binary (expand-file-name "target/nelisp" default-directory)))
    (unless (file-executable-p binary)
      (ert-skip "target/nelisp is not built; standalone-reader gate owns it"))
    (with-temp-buffer
      (let ((rc (call-process binary nil t nil "--eval" expression)))
        (unless (= rc 0)
          (ert-fail (format "standalone expression failed: rc=%S output=%S"
                            rc (buffer-string))))
        (string-trim-right (buffer-string))))))

(defconst nelisp-stdlib-segf-time-fixtures
  '((0 . "1970-01-01 00:00:00 Thu +0000")
    (1234567890 . "2009-02-13 23:31:30 Fri +0000")
    (951782400 . "2000-02-29 00:00:00 Tue +0000")   ; leap day
    (946684799 . "1999-12-31 23:59:59 Fri +0000")   ; year boundary -1s
    (946684800 . "2000-01-01 00:00:00 Sat +0000")   ; year boundary
    (-86400 . "1969-12-31 00:00:00 Wed +0000")      ; pre-epoch, pre-2000
    (2147483648 . "2038-01-19 03:14:08 Tue +0000")) ; past 32-bit rollover
  "(EPOCH . EXPECTED) pairs for `%Y-%m-%d %H:%M:%S %a %z' at ZONE=t.")

(ert-deftest nelisp-stdlib-segf-format-time-string-utc-fixtures ()
  "`format-time-string' matches Emacs 31.1 byte for byte at ZONE=t
across a leap day, a year boundary (both sides) and pre-2000/pre-epoch
dates -- the fixture table doubles as the against-the-bug reproducer:
every value here answered the literal string \"1970-01-01\" before this
segment's fix, regardless of TIME or FORMAT-STRING."
  (dolist (pair nelisp-stdlib-segf-time-fixtures)
    (let* ((epoch (car pair))
           (want (concat "\"" (cdr pair) "\""))
           (got (nelisp-stdlib-segf--standalone-eval
                 (format "(format-time-string \"%%Y-%%m-%%d %%H:%%M:%%S %%a %%z\" %d t)"
                         epoch))))
      (should (equal got want)))))

(ert-deftest nelisp-stdlib-segf-format-time-string-directives ()
  "Every directive in the supported set, plus `%%', at one fixed time."
  (let ((se #'nelisp-stdlib-segf--standalone-eval))
    (should (equal (funcall se "(format-time-string \"%Y\" 1234567890 t)")
                    "\"2009\""))
    (should (equal (funcall se "(format-time-string \"%y\" 1234567890 t)")
                    "\"09\""))
    (should (equal (funcall se "(format-time-string \"%m\" 1234567890 t)")
                    "\"02\""))
    (should (equal (funcall se "(format-time-string \"%d\" 1234567890 t)")
                    "\"13\""))
    (should (equal (funcall se "(format-time-string \"%e\" 1234567890 t)")
                    "\"13\""))
    (should (equal (funcall se "(format-time-string \"%e\" 0 t)") "\" 1\""))
    (should (equal (funcall se "(format-time-string \"%H\" 1234567890 t)")
                    "\"23\""))
    (should (equal (funcall se "(format-time-string \"%M\" 1234567890 t)")
                    "\"31\""))
    (should (equal (funcall se "(format-time-string \"%S\" 1234567890 t)")
                    "\"30\""))
    (should (equal (funcall se "(format-time-string \"%b\" 1234567890 t)")
                    "\"Feb\""))
    (should (equal (funcall se "(format-time-string \"%a\" 1234567890 t)")
                    "\"Fri\""))
    (should (equal (funcall se "(format-time-string \"%T\" 1234567890 t)")
                    "\"23:31:30\""))
    (should (equal (funcall se "(format-time-string \"%F\" 1234567890 t)")
                    "\"2009-02-13\""))
    (should (equal (funcall se "(format-time-string \"%s\" 1234567890 t)")
                    "\"1234567890\""))
    (should (equal (funcall se "(format-time-string \"%z\" 1234567890 t)")
                    "\"+0000\""))
    (should (equal (funcall se "(format-time-string \"%z\" 0 32400)")
                    "\"+0900\""))
    (should (equal (funcall se "(format-time-string \"%N\" 1234567890 t)")
                    "\"000000000\""))
    (should (equal (funcall se "(format-time-string \"100%%\" 0 t)")
                    "\"100%\""))))

(ert-deftest nelisp-stdlib-segf-format-time-string-unsupported-directive ()
  "An unknown directive is copied through, as GNU's strftime port does.
The runtime has used GNU's timefns since 0c7099cc3 (v21 timefmt); the
earlier hand-written version signalled instead."
  (let ((binary (expand-file-name "target/nelisp" default-directory)))
    (unless (file-executable-p binary)
      (ert-skip "target/nelisp is not built; standalone-reader gate owns it"))
    (should (equal (nelisp-stdlib-segf--standalone-eval
                    "(format-time-string \"%Q\" 0 t)")
                   (prin1-to-string (format-time-string "%Q" 0 t))))))

(ert-deftest nelisp-stdlib-segf-decode-time-utc ()
  "`decode-time' at ZONE=t matches Emacs 31.1's (SEC MIN HOUR DAY MONTH
YEAR DOW DST UTCOFF) shape, DST always nil, UTCOFF always 0."
  (should (equal (nelisp-stdlib-segf--standalone-eval "(decode-time 0 t)")
                  "(0 0 0 1 1 1970 4 nil 0)"))
  (should (equal (nelisp-stdlib-segf--standalone-eval
                  "(decode-time 951782400 t)")
                  "(0 0 0 29 2 2000 2 nil 0)")))

(ert-deftest nelisp-stdlib-segf-decode-time-integer-zone ()
  "An explicit integer ZONE shifts the fields and is echoed as UTCOFF."
  (should (equal (nelisp-stdlib-segf--standalone-eval "(decode-time 0 32400)")
                  "(0 0 9 1 1 1970 4 nil 32400)")))

(ert-deftest nelisp-stdlib-segf-encode-decode-roundtrip ()
  "`(encode-time (decode-time TIME t))' round-trips TIME, across the
same fixture dates used for the `format-time-string' UTC check.
The value is in GNU's form: a (HI LO) list while `current-time-list'
is t, as in GNU's timefns, which the runtime has used since 0c7099cc3."
  (dolist (pair nelisp-stdlib-segf-time-fixtures)
    (let ((epoch (car pair)))
      (should (equal (nelisp-stdlib-segf--standalone-eval
                       (format "(encode-time (decode-time %d t))" epoch))
                      (prin1-to-string (encode-time (decode-time epoch t)))))
      (should (= (time-convert
                  (car (read-from-string
                        (nelisp-stdlib-segf--standalone-eval
                         (format "(encode-time (decode-time %d t))" epoch))))
                  'integer)
                 epoch)))))

(ert-deftest nelisp-stdlib-segf-current-time-string-shape ()
  "`current-time-string' has the classic asctime-ish shape."
  (should (equal (nelisp-stdlib-segf--standalone-eval
                  "(current-time-string 0 t)")
                  "\"Thu Jan  1 00:00:00 1970\"")))

;; Segment F item 2: `cl-letf' read the symbol to rebind out of PLACE's
;; own source text (`(cadr (cadr place))'), so `(symbol-function EXPR)'
;; only worked when EXPR was a literally quoted symbol; a variable
;; holding a symbol signalled `wrong-type-argument listp EXPR' instead
;; of being evaluated.  Reproducer and fix both from the task brief.
(ert-deftest nelisp-stdlib-segf-cl-letf-non-literal-symbol-function ()
  "A non-literal `(symbol-function EXPR)' place is evaluated, not read."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(progn (fset 'foo (lambda () 1))
             (let ((c 'foo))
               (cl-letf (((symbol-function c) (lambda () 2)))
                 (funcall 'foo))))")
    "2"))
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(progn (fset 'foo (lambda () 1))
             (let ((c 'foo))
               (cl-letf (((symbol-function c) (lambda () 2)))
                 (funcall 'foo)))
             (funcall 'foo))")
    "1")))

(ert-deftest nelisp-stdlib-segf-cl-letf-literal-symbol-function-still-works ()
  "The pre-existing literal-quoted-symbol place is unaffected."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(progn (fset 'foo2 (lambda () 10))
             (cl-letf (((symbol-function 'foo2) (lambda () 20)))
               (funcall 'foo2)))")
    "20")))

(ert-deftest nelisp-stdlib-segf-cl-letf-unbound-function-restored ()
  "A place whose function was unbound before is unbound again after."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(let ((c 'nelisp-stdlib-segf-cl-letf-unbound-probe))
        (cl-letf (((symbol-function c) (lambda () 1))) (funcall c))
        (fboundp c))")
    "nil")))

(ert-deftest nelisp-stdlib-segf-cl-letf-non-literal-symbol-value ()
  "A non-literal `(symbol-value EXPR)' place is evaluated, not read."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(progn (defvar nelisp-stdlib-segf-zz 1)
             (let ((c 'nelisp-stdlib-segf-zz))
               (cl-letf (((symbol-value c) 99)) nelisp-stdlib-segf-zz)))")
    "99")))

;; Segment F item 3: `copy-tree''s bridge stub in
;; scripts/nelisp-stdlib-prelude.el took `_vecp' (underscore-prefixed:
;; deliberately ignored), so a vector reached through TREE was always
;; shared with the original even when VECP was non-nil. Reproducer and
;; extra edge cases (vector-in-vector, cons-in-vector, no-vecp sharing)
;; all verified against Emacs 31.1 before writing the fix.
(ert-deftest nelisp-stdlib-segf-copy-tree-vecp-deep-copies-vector ()
  "VECP non-nil deep-copies a vector reached through the tree."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(let* ((v (vector 1 2 3)) (c (copy-tree (list :a v) t)))
        (aset (plist-get c :a) 0 99)
        v)")
    "[1 2 3]")))

(ert-deftest nelisp-stdlib-segf-copy-tree-no-vecp-still-shares ()
  "Without VECP, a vector inside the tree is shared, not copied."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(let* ((v (vector 1 2 3)) (c (copy-tree (list :a v))))
        (eq (plist-get c :a) v))")
    "t")))

(ert-deftest nelisp-stdlib-segf-copy-tree-vecp-nested-vector-in-vector ()
  "VECP recurses into a vector nested inside another vector."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(let* ((inner (vector 1 2)) (outer (vector inner 9))
             (c (copy-tree outer t)))
        (aset (aref c 0) 0 77)
        inner)")
    "[1 2]")))

(ert-deftest nelisp-stdlib-segf-copy-tree-vecp-cons-in-vector ()
  "VECP still deep-copies a cons found inside a vector."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(let* ((cn (cons 1 2)) (v (vector cn 9)) (c (copy-tree v t)))
        (setcar (aref c 0) 55)
        cn)")
    "(1 . 2)")))

;; Segment F item 5: `cl-count'/`cl-remove'/`cl-delete'/`cl-assoc'/
;; `cl-sort'/`cl-remove-duplicates' each took `&rest _' and discarded
;; every keyword, so `:key'/`:test' were silently ignored. Reproducer
;; and expected values (including cl-assoc's `eql'-not-`equal' default,
;; a real behavior change from the old always-`assoc' stub) all
;; verified against Emacs 31.1 before writing the fix.
(ert-deftest nelisp-stdlib-segf-cl-count-key-test ()
  "The task's own reproducer: :key #'car :test #'equal."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(cl-count \"a\" (list (cons \"a\" 1) (cons \"b\" 2))
                 :key #'car :test #'equal)")
    "1")))

(ert-deftest nelisp-stdlib-segf-cl-count-default-eql ()
  "No keywords: default test is `eql', matching the old behavior."
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(cl-count 2 (list 1 2 3 2))")
          "2")))

(ert-deftest nelisp-stdlib-segf-cl-remove-key-test ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(cl-remove \"a\" (list (cons \"a\" 1) (cons \"b\" 2))
                  :key #'car :test #'equal)")
    "((\"b\" . 2))")))

(ert-deftest nelisp-stdlib-segf-cl-delete-test-keyword ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(cl-delete 2 (list 1 2 3 2 4) :test #'=)")
          "(1 3 4)")))

(ert-deftest nelisp-stdlib-segf-cl-assoc-default-is-eql-not-equal ()
  "cl-assoc's default test is `eql', unlike plain `assoc' (`equal') --
a real behavior change from the stub this replaces, which always
called `assoc'."
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(cl-assoc \"a\" (list (cons \"a\" 1)))")
          "nil"))
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(cl-assoc \"a\" (list (cons \"a\" 1)) :test #'equal)")
          "(\"a\" . 1)")))

(ert-deftest nelisp-stdlib-segf-cl-assoc-key ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(cl-assoc 1 (list (cons (cons 1 :x) :a) (cons (cons 2 :y) :b))
                 :key #'car)")
    "((1 . :x) . :a)")))

(ert-deftest nelisp-stdlib-segf-cl-sort-key ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(cl-sort (list (cons 3 :c) (cons 1 :a) (cons 2 :b)) #'< :key #'car)")
    "((1 . :a) (2 . :b) (3 . :c))")))

(ert-deftest nelisp-stdlib-segf-cl-remove-duplicates-default-keeps-last ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(cl-remove-duplicates (list 1 2 1 3 2))")
          "(1 3 2)")))

(ert-deftest nelisp-stdlib-segf-cl-remove-duplicates-from-end-keeps-first ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(cl-remove-duplicates (list 1 2 1 3 2) :from-end t)")
          "(1 2 3)")))

;; Segment F item 6: `setf' signalled "setf: unsupported place cadr"
;; for any place headed by a `c[ad]{2,4}r' accessor (cadr/caddr/caar/
;; ...), even though each is just a composition of the `car'/`cdr'
;; places `setf' already handles. All values verified against Emacs
;; 31.1 before writing the fix.
(ert-deftest nelisp-stdlib-segf-setf-caddr ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (list 1 2 3 4))) (setf (caddr x) 99) x)")
          "(1 2 99 4)")))

(ert-deftest nelisp-stdlib-segf-setf-cadddr ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (list 1 2 3 4 5))) (setf (cadddr x) 100) x)")
          "(1 2 3 100 5)")))

(ert-deftest nelisp-stdlib-segf-setf-caar-cdar ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (list (list 1 2) 3))) (setf (caar x) 100) x)")
          "((100 2) 3)"))
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (cons (cons 1 2) 3))) (setf (cdar x) 100) x)")
          "((1 . 100) . 3)")))

(ert-deftest nelisp-stdlib-segf-setf-cddddr-four-letters ()
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (list 1 2 3 4 5 6))) (setf (cddddr x) (list 99)) x)")
          "(1 2 3 4 99)")))

(ert-deftest nelisp-stdlib-segf-setf-nested-plist-get-cadr-plist-get ()
  "The task's own reproducer: a plist-get place whose PLIST argument is
itself a cadr of another plist-get."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(let* ((inner (list :step 0 :extra 1))
             (v (list 'ignored inner))
             (x (list :trajectory v)))
        (setf (plist-get (cadr (plist-get x :trajectory)) :step) 1)
        x)")
    "(:trajectory (ignored (:step 1 :extra 1)))")))

(ert-deftest nelisp-stdlib-segf-setf-car-cdr-still-work ()
  "Pre-existing base cases (car/cdr) are unaffected by the new branch."
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (cons 1 2))) (setf (car x) 9) x)")
          "(9 . 2)"))
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(let ((x (cons 1 2))) (setf (cdr x) 9) x)")
          "(1 . 9)")))

;; Segment F item 8: `buffer-local-value' was void (1 of 3 ui-test
;; failures). Reads VARIABLE's value with BUFFER current; does NOT
;; itself make VARIABLE buffer-local. The other 2 ui-test failures need
;; real per-buffer bindings (make-local-variable, setq-local as more
;; than an alias) -- a separate, unimplemented subsystem, not attempted
;; here (see this segment's final report).
(ert-deftest nelisp-stdlib-segf-buffer-local-value-reads-in-buffer ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(progn (defvar nelisp-segf-blv-var 7)
             (let ((b (generate-new-buffer \"nelisp-segf-blv-probe\")))
               (with-current-buffer b
                 (defvar nelisp-segf-blv-var2 99))
               (buffer-local-value 'nelisp-segf-blv-var2 b)))")
    "99")))

;; Segment F item 4: `rx' was void (the only call site in the agent
;; tree has no `(require 'rx)', matching real Emacs where `rx' is
;; preloaded). Verified behaviorally against Emacs 31.1 -- MATCHING
;; results, not byte-identical regex text, which the task does not
;; require and this shim's own commentary explains it does not
;; attempt (no regexp-opt trie, no single-char `or' -> char-class
;; optimization, etc).
(ert-deftest nelisp-stdlib-segf-rx-task-callsite ()
  "The exact call site from ../nelisp-agent this item exists for."
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(list (string-match
             (rx string-start (= 64 (in \"a-f0-9\")) string-end)
             (make-string 64 ?a))
            (string-match
             (rx string-start (= 64 (in \"a-f0-9\")) string-end)
             (make-string 63 ?a))
            (string-match
             (rx string-start (= 64 (in \"a-f0-9\")) string-end)
             (concat (make-string 32 ?a) (make-string 32 ?f))))")
    "(0 nil 0)")))

(ert-deftest nelisp-stdlib-segf-rx-available-without-require ()
  "`rx' works with no `(require 'rx)', matching real Emacs."
  (should
   (equal (nelisp-stdlib-segf--standalone-eval "(stringp (rx \"a\"))")
          "t")))

(ert-deftest nelisp-stdlib-segf-rx-or-seq-group ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(list (string-match (rx (or \"cat\" \"dog\")) \"dog\")
            (string-match (rx (seq \"a\" (or \"b\" \"c\") \"d\")) \"acd\")
            (string-match (rx (seq \"a\" (or \"b\" \"c\") \"d\")) \"aed\")
            (let ((s \"12-3\"))
              (string-match (rx (group (+ digit)) \"-\" (group-n 3 (+ digit))) s)
              (match-string 3 s)))")
    "(0 0 nil \"3\")")))

;; `backref' is NOT in this item's required coverage list (the task's
;; "Cover at least" enumeration omits it; only the shim's own header
;; commentary claims it), and is deliberately not exercised end to end
;; here: `rx' correctly emits `\1' for `(backref 1)', but the
;; standalone runtime's OWN regexp engine does not implement
;; backreferences at all -- `(string-match "\\(a\\)\\1" "aa")` is nil
;; on the standalone binary where Emacs answers 0, for a plain
;; hand-written regexp with no `rx' involved. That is a separate,
;; pre-existing gap in the regexp engine, well outside this segment's
;; files (scripts/nelisp-stdlib-prelude.el, lisp/nelisp-stdlib-misc.el,
;; lisp/nelisp-stdlib-plist-str.el, lisp/nelisp-cl-macros.el), and is
;; reported rather than silently worked around.
(ert-deftest nelisp-stdlib-segf-rx-backref-emits-correct-text ()
  "`rx' emits the right regexp text for `backref' even though the
standalone regexp engine cannot execute it (see the commentary above)."
  (should
   (equal (nelisp-stdlib-segf--standalone-eval
           "(rx (group \"x\") (backref 1))")
          "\"\\\\(x\\\\)\\\\1\"")))

(ert-deftest nelisp-stdlib-segf-rx-repeat-family ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(list (string-match (rx (= 3 \"a\")) \"aaa\")
            (string-match (rx (= 3 \"a\")) \"aa\")
            (string-match (rx (>= 2 \"b\")) \"bbbb\")
            (string-match (rx (** 1 3 \"c\")) \"cccc\")
            (string-match (rx (* \"d\") \"e\") \"e\")
            (string-match (rx (+ \"e\")) \"\")
            (string-match (rx (\\? \"f\") \"g\") \"g\"))")
    "(0 nil 0 0 0 nil 0)")))

(ert-deftest nelisp-stdlib-segf-rx-any-negation-and-anchors ()
  (should
   (equal
    (nelisp-stdlib-segf--standalone-eval
     "(list (string-match (rx (not (any \"abc\"))) \"d\")
            (string-match (rx (not (any \"abc\"))) \"a\")
            (string-match (rx bos \"hi\" eos) \"hi\")
            (string-match (rx bos \"hi\" eos) \"xhi\")
            (string-match (rx word-start \"a\" word-end) \"cat a dog\"))")
    "(0 nil 0 nil 4)")))

;;; Phase 5-E.0 primitives (MCP server I/O + file tool dispatchers) ---

(ert-deftest nelisp-stdlib-phase5e-princ-terpri-routable ()
  "`princ' / `terpri' must resolve through the primitive table so
the MCP server stdio runner can emit JSON lines.  Using the host
standard-output to a temp buffer keeps the test side-effect-free."
  (let ((buf (generate-new-buffer " *nelisp-princ-test*")))
    (unwind-protect
        (let ((standard-output buf))
          (nelisp-eval '(princ "hello"))
          (nelisp-eval '(terpri))
          (with-current-buffer buf
            (should (string= (buffer-string) "hello\n"))))
      (kill-buffer buf))))

(ert-deftest nelisp-stdlib-phase5e-read-from-minibuffer-resolvable ()
  "`read-from-minibuffer' must be resolvable from NeLisp for the
stdio runner (actual stdin read only exercised in integration)."
  (should (not (eq (gethash 'read-from-minibuffer nelisp--functions
                             nelisp--unbound)
                   nelisp--unbound))))

(ert-deftest nelisp-stdlib-phase5e-insert-file-contents-roundtrip ()
  "`insert-file-contents' + `buffer-string' compose into file-read."
  (let* ((tmp (make-temp-file "nelisp-e0-"))
         (body "nelisp-phase5e\nline2\n"))
    (unwind-protect
        (progn
          (with-temp-file tmp (insert body))
          (with-temp-buffer
            (nelisp-eval `(insert-file-contents ,tmp))
            (should (string= (nelisp-eval '(buffer-string)) body))))
      (delete-file tmp))))

(ert-deftest nelisp-stdlib-phase5e-file-name-extension-cases ()
  (should (string= "el" (nelisp-eval '(file-name-extension "foo.el"))))
  (should (string= "org" (nelisp-eval '(file-name-extension "dir/a.org"))))
  (should (null (nelisp-eval '(file-name-extension "README")))))

(ert-deftest nelisp-stdlib-phase5e-generate-new-buffer-and-kill ()
  "`generate-new-buffer' creates live buffer, `kill-buffer' (looked
up by name since NeLisp cannot embed buffer objects in sexps)
removes it."
  (let* ((name " *nelisp-e0-gen*")
         (b (nelisp-eval `(generate-new-buffer ,name))))
    (should (bufferp b))
    (should (buffer-live-p b))
    (unwind-protect
        (nelisp-eval `(kill-buffer ,(buffer-name b)))
      (when (buffer-live-p b) (kill-buffer b)))
    (should-not (buffer-live-p b))))

(ert-deftest nelisp-stdlib-phase5e-line-number-at-pos ()
  "`line-number-at-pos' reflects position inside a temp buffer."
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (goto-char (point-min))
    (forward-line 2)
    (should (= 3 (nelisp-eval '(line-number-at-pos))))))

(ert-deftest nelisp-stdlib-phase5e-match-string-capture ()
  "`match-string' after `re-search-forward' captures groups."
  (with-temp-buffer
    (insert "foo=bar\n")
    (goto-char (point-min))
    (nelisp-eval '(re-search-forward "foo=\\([a-z]+\\)"))
    (should (string= "bar" (nelisp-eval '(match-string 1))))))

(ert-deftest nelisp-stdlib-phase5e-alist-get-basic ()
  (should (= 1 (nelisp-eval '(alist-get 'a '((a . 1) (b . 2))))))
  (should (eq 'missing
              (nelisp-eval
               '(alist-get 'c '((a . 1)) 'missing)))))

(ert-deftest nelisp-stdlib-phase5e-alist-get-string-testfn ()
  "`alist-get' with #'equal supports string keys (MCP params shape)."
  (should (= 42
             (nelisp-eval
              '(alist-get "k" '(("k" . 42) ("z" . 0)) nil nil #'equal)))))

(ert-deftest nelisp-stdlib-alist-get-nested-cons-value ()
  "Regression: `alist-get' must return the matched pair's `cdr' verbatim,
even when that cdr is itself a cons (= nested alist).

Prior bug (= `(if (consp tail) (car tail) tail)') collapsed nested
alist values into their `car', corrupting the MCP request shape
`((params . ((name . \"X\") (arguments)))' into `(name . \"X\")' and
tripping the JIT trampoline on the downstream `alist-get' walk."
  ;; Reset like the sibling tests: the load-time evaluator state cannot run
  ;; the vendored `ignore' (its body holds `(interactive)') until a reset
  ;; installs the core macros, so this test must not depend on test order.
  (nelisp--reset)
  (let* ((req '((jsonrpc . "2.0")
                (method  . "tools/call")
                (params  . ((name . "X") (arguments)))
                (id      . 3))))
    (should (equal '((name . "X") (arguments))
                   (nelisp-eval `(alist-get 'params ',req))))
    (should (equal "X"
                   (nelisp-eval
                    `(alist-get 'name
                                (alist-get 'params ',req)))))))

;;;; Phase 5-F.1.0 — sqlite primitives (anvil-state port 前提)

(ert-deftest nelisp-stdlib-phase5f10-sqlite-available-p ()
  "`sqlite-available-p' exposed as NeLisp primitive (Emacs 29+ で t)。"
  (skip-unless (fboundp 'sqlite-available-p))
  (should (eq (nelisp-eval '(sqlite-available-p))
              (sqlite-available-p))))

(ert-deftest nelisp-stdlib-phase5f10-sqlite-open-close-roundtrip ()
  "`sqlite-open' → `sqlitep' predicate → `sqlite-close' の round trip。"
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (let ((tmp (make-temp-file "nelisp-sqlite-test-" nil ".db")))
    (unwind-protect
        (let ((db (nelisp-eval `(sqlite-open ,tmp))))
          (should (nelisp-eval `(sqlitep ',db)))
          (should (eq t (nelisp-eval `(sqlite-close ',db)))))
      (ignore-errors (delete-file tmp)))))

(ert-deftest nelisp-stdlib-phase5f10-sqlite-execute-select-basic ()
  "`sqlite-execute' で CREATE + INSERT、`sqlite-select' で読み出し。"
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (let ((tmp (make-temp-file "nelisp-sqlite-test-" nil ".db")))
    (unwind-protect
        (let ((db (nelisp-eval `(sqlite-open ,tmp))))
          (nelisp-eval
           `(sqlite-execute
             ',db "CREATE TABLE t(k TEXT PRIMARY KEY, v TEXT)"))
          (nelisp-eval
           `(sqlite-execute
             ',db "INSERT INTO t(k, v) VALUES ('a', '1')"))
          (let ((rows (nelisp-eval
                       `(sqlite-select
                         ',db "SELECT k, v FROM t ORDER BY k"))))
            (should (equal rows '(("a" "1")))))
          (nelisp-eval `(sqlite-close ',db)))
      (ignore-errors (delete-file tmp)))))

(provide 'nelisp-stdlib-test)

;;; nelisp-stdlib-test.el ends here
