;;; nelisp-regexp-prefilter-test.el --- string-match prefilter checks -*- lexical-binding: t; -*-

;; Differential checks against GNU Emacs for the first-character prefilter of
;; `nlre--string-match-entry' and `nlre--string-match-p-entry' in
;; lisp/nelisp-stdlib-regexp.el.  Runs in host Emacs.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-stdlib-regexp
         (expand-file-name "../lisp/nelisp-stdlib-regexp.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest nelisp-regexp-prefix-after-assertions ()
  "Cold font-lock candidates retain a literal scan through assertions."
  (should (equal (nlre--leading-literal-text
                  '((:symedge nil) (:lit 58) (:plus (:word nil)))) ":"))
  (should (equal (nlre--leading-literal-text
                  '((:bol) (:wordedge nil) (:lit 115) (:lit 114) (:lit 99)))
                 "src"))
  (should (equal (nlre--leading-literal-text '((:lit 40) (:group 1 (:lit 97)))) "("))
  (should-not (nlre--leading-literal-text '((:opt (:lit 97)) (:lit 98))))
  (should-not (nlre--leading-literal-text '((:symedge nil)))))

(defconst nlre-prefilter--patterns
  '("\\`tramp-compat-" "\\`[[:alnum:]]" "\\`[[:alpha:]]" "\\`[[:digit:]]"
    "\\`[[:xdigit:]]" "abc" "\\`Foo" "\\`k" "\\`-" "Foo" "\\`a b" "a b"
    "\\`[[:upper:]]" "\\`[[:space:]]" "\\`tramp-compat-.*" "\\`é" "é" "\\`a\\|b"
    "\\`a*" "\\`.")
  "Patterns that do and do not have a prefilter plan.")

(defconst nlre-prefilter--subjects
  (append '("" "nil" "tramp-compat-x" "tramp-compat" "Tramp-Compat-x" "xtramp-compat-"
            "abc" "xabcx" "ABC" "Foo" "foo" "xFOOx" "K" "k" "\N{KELVIN SIGN}" "é" "éa"
            "a b" "a  b" "." "_" " " "\n" "~" "9" "f" "F" "g")
          (let ((all nil) (c 0))
            (while (< c 128)
              (push (string c) all)
              (push (string c ?z) all)
              (setq c (1+ c)))
            (nreverse all))
          (list (string-to-multibyte "abc") (string-as-unibyte "\351a") "\351"))
  "Subjects: every ASCII character alone and as a prefix, plus non-ASCII text.")

(ert-deftest nelisp-regexp-prefilter-matches-gnu ()
  "Result and match data equal GNU's for both fold states."
  (let ((bad nil))
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dolist (re nlre-prefilter--patterns)
          (dolist (s nlre-prefilter--subjects)
            (set-match-data nil)
            (setq nlre--last-buffer nil nlre--last-caps nil)
            (let* ((expected (string-match re s))
                   (expected-data (match-data))
                   (actual (nlre--string-match-entry re s))
                   (actual-data (nlre-match-data))
                   (p (nlre--string-match-p-entry re s)))
              (unless (and (equal actual expected)
                           (equal actual-data expected-data)
                           (eq (and p t) (and expected t)))
                (push (list fold re s actual expected actual-data expected-data) bad)))))))
    (should (equal bad nil))))

(ert-deftest nelisp-regexp-prefilter-keeps-match-data-on-failure ()
  "A prefiltered failure leaves the previous match data in place."
  (dolist (fold '(nil t))
    (let ((case-fold-search fold))
      (setq nlre--last-buffer nil)
      (nlre-string-match "\\(o\\)" "foo")
      (let ((before (nlre-match-data)))
        (dolist (call '(("\\`tramp-compat-" "nil") ("\\`[[:alnum:]]" ".")
                        ("abc" "xyz") ("\\`[[:alnum:]]" "")))
          (should-not (apply #'nlre--string-match-entry call))
          (should-not (apply #'nlre--string-match-entry (append call '(nil t))))
          (should-not (apply #'nlre--string-match-p-entry call))
          (should (equal (nlre-match-data) before)))))))

(ert-deftest nelisp-regexp-prefilter-clears-buffer-owner ()
  "A failed `string-match' still marks the match data as string offsets."
  (let ((nlre--last-buffer 'some-buffer))
    (should-not (nlre--string-match-entry "\\`tramp-compat-" "nil"))
    (should-not nlre--last-buffer))
  (let ((nlre--last-buffer 'some-buffer))
    (should-not (nlre--string-match-entry "\\`tramp-compat-" "nil" nil t))
    (should (eq nlre--last-buffer 'some-buffer))))

(ert-deftest nelisp-regexp-prefilter-respects-search-spaces ()
  "A literal space is not a plain character when `search-spaces-regexp' is set."
  (let ((search-spaces-regexp "[ \t]+") (case-fold-search nil))
    (dolist (call '(("a b" "a   b") ("\\`a b" "a\tb") ("a b" "ab")))
      (should (equal (apply #'nlre--string-match-entry call)
                     (apply #'string-match call))))))

(ert-deftest nelisp-regexp-prefilter-custom-case-table ()
  "A canon that folds ASCII differently disables the prefilter."
  (let ((standard (standard-case-table)) (custom (copy-case-table (standard-case-table))))
    (unwind-protect
        (let ((case-fold-search t))
          (with-temp-buffer
            (set-case-syntax-pair ?x ?y custom)
            (set-case-table custom)
            (dolist (call '(("\\`x" "y") ("\\`X" "Y") ("\\`y" "x") ("x" "y")
                            ("\\`[[:alnum:]]" "x")))
              (should (equal (apply #'nlre--string-match-entry call)
                             (apply #'string-match call))))))
      (set-case-table standard))))

(ert-deftest nelisp-regexp-prefilter-errors-and-start ()
  "Errors and START arguments are those of the matcher."
  (dolist (bad '((1 "a") ("a" 1) ("\\`a" "abc" 9) ("\\`a" "abc" -9) ("\\`a" "abc" x)
                 ("\\(" "foo")))
    (should (equal (car (should-error (apply #'nlre--string-match-entry bad)))
                   (car (should-error (apply #'string-match bad))))))
  (dolist (call '(("\\`a" "ba" 1) ("\\`a" "ab" 0) ("\\`a" "ba" -1) ("abc" "xabc" 1)))
    (should (equal (apply #'nlre--string-match-entry call)
                   (apply #'string-match call)))))

(provide 'nelisp-regexp-prefilter-test)
;;; nelisp-regexp-prefilter-test.el ends here
