;;; nelisp-printer-fastpath-test.el --- structural pins for the fmt1 printer  -*- lexical-binding: t; -*-

;;; Commentary:

;; Structural tests: read defuns of the fmt1 native printer from the build
;; script and assert on their shape.  NELISP_PRINTER_FASTPATH_BUILD points at
;; another copy of the build script.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-bytecode-stackset-fast-test)

(defconst nelisp-printer-fastpath-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defun nelisp-printer-fastpath-test--build ()
  (or (getenv "NELISP_PRINTER_FASTPATH_BUILD")
      (expand-file-name "../scripts/nelisp-standalone-build.el"
                        nelisp-printer-fastpath-test--dir)))

(defun nelisp-printer-fastpath-test--defun (name)
  "Return the defun text of NAME from the build script, or nil."
  (with-temp-buffer
    (insert-file-contents (nelisp-printer-fastpath-test--build))
    (when (re-search-forward (concat "^    (defun " (regexp-quote name) "[ \n]") nil t)
      (goto-char (match-beginning 0))
      (let ((start (point)))
        (forward-sexp)
        (buffer-substring-no-properties start (point))))))

(defun nelisp-printer-fastpath-test--has (name regexp)
  (let ((text (nelisp-printer-fastpath-test--defun name)))
    (and text (string-match-p regexp text))))

(defun nelisp-printer-fastpath-test--vars-ok (changed)
  "Run the production `bf_pf_vars_ok' with the variables CHANGED non-default.
Return (ANSWER . MODE), MODE being what it caches in ST slot 1."
  (let ((mem (make-hash-table)) (names (make-hash-table))
        (saved nil) (settings 1000) (st 2000))
    ;; The slot of each variable, as the production cache filler records it.
    (let ((todo (list (read (nelisp-printer-fastpath-test--defun
                             "bf_pf_fill_symbols")))))
      (while todo
        (pcase (pop todo)
          (`(ptr-write-u64 settings ,slot (nl_word_canon ',name))
           (puthash slot name names))
          ((and (pred consp) node)
           (push (car node) todo) (push (cdr node) todo)))))
    (dolist (v changed) (should (memq v (hash-table-values names))))
    (cl-letf (((symbol-function 'ptr-read-u64)
               (lambda (p o) (gethash (+ p o) mem 0)))
              ((symbol-function 'ptr-write-u64)
               (lambda (p o v) (puthash (+ p o) v mem) 0))
              ((symbol-function 'bf_pf_symbol_cache) (lambda (_) settings))
              ((symbol-function 'bf_pf_defaults_p) (lambda (&rest _) 0))
              ((symbol-function 'bf_pf_locals_differ_p) (lambda (&rest _) 0))
              ;; WORD 3 is nil, 7 is t; only `print-quoted' defaults to t.
              ((symbol-function 'bf_pf_setting_w)
               (lambda (_ _ slot)
                 (let ((name (gethash slot names)))
                   (if (eq (not (memq name changed)) (eq name 'print-quoted))
                       7 3)))))
      (unwind-protect
          (progn
            (dolist (n '("bf_pf_nv" "bf_pf_vars_ok"))
              (let ((form (read (nelisp-printer-fastpath-test--defun n)))
                    (sym (intern n)))
                (push (cons sym (and (fboundp sym) (symbol-function sym))) saved)
                (fset sym (eval (cons 'lambda (cddr (sst--host-form form))) t))))
            (cons (bf_pf_vars_ok 0 st) (gethash (+ st 8) mem)))
        (dolist (s saved)
          (if (cdr s) (fset (car s) (cdr s)) (fmakunbound (car s))))))))

(ert-deftest nelisp-printer-fastpath-escape-vars-do-not-decline ()
  "escape-nonascii, escape-multibyte and gensym no longer force a decline."
  ;; They feed mode flags (16 + F); they are not in the decline chain.
  (should (equal (nelisp-printer-fastpath-test--vars-ok nil) '(1 . 1)))
  (pcase-dolist (`(,vars ,flags)
                 '(((print-escape-nonascii) 1)
                   ((print-escape-multibyte) 1)
                   ((print-gensym) 2)
                   ((print-quoted) 4)
                   ((print-escape-newlines) 8)
                   ((print-escape-nonascii print-gensym print-quoted
                                           print-escape-newlines)
                    15)))
    (should (equal (cons vars (nelisp-printer-fastpath-test--vars-ok vars))
                   (cons vars (cons 1 (+ 16 flags))))))
  ;; A variable the native printer cannot honour still declines.
  (should (equal (nelisp-printer-fastpath-test--vars-ok '(print-length))
                 '(0 . 2))))

(ert-deftest nelisp-printer-fastpath-strings-ascii-only-in-escape-mode ()
  (should (nelisp-printer-fastpath-test--defun "bf_pf_strict_ascii_p"))
  (should (nelisp-printer-fastpath-test--has "bf_pf_str" "bf_pf_strict_ascii_p st"))
  (should (nelisp-printer-fastpath-test--has "bf_pf_str" "(defun bf_pf_str (ms s esc st)")))

(ert-deftest nelisp-printer-fastpath-symbols-interned-under-gensym ()
  (should (nelisp-printer-fastpath-test--defun "bf_pf_strict_interned_p"))
  (should (nelisp-printer-fastpath-test--has "bf_pf_sym" "bf_pf_strict_interned_p st"))
  (should (nelisp-printer-fastpath-test--has "bf_pf_sym" "(nl_val_tag a) 4")))

(ert-deftest nelisp-printer-fastpath-tick-budget-covers-large-acyclic-data ()
  "The tick budget lets the native printer finish large acyclic data."
  (should (nelisp-printer-fastpath-test--has "bf_pf_top" "(ptr-write-u64 st 0 16777216)"))
  (should-not (nelisp-printer-fastpath-test--has "bf_pf_top" "(ptr-write-u64 st 0 100000)")))

(provide 'nelisp-printer-fastpath-test)
;;; nelisp-printer-fastpath-test.el ends here
