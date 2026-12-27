;;; -*- lexical-binding: t -*-
;; Syntax-class searches repeated under a table which inherits from
;; `emacs-lisp-mode-syntax-table', while part of the buffer is still to be
;; propertized or `parse-sexp-lookup-properties' is set.  Every search of a
;; row is the same, so a stale native context shows as a later nil.
(require 'elisp-mode)
(dolist (table (list 'child 'grandchild 'mode 'standard-child))
  (dolist (setup '(none lookup propertize both done))
    (with-temp-buffer
      (insert "R A. foo-bar_baz \"s\" ;c\n")
      (when (memq setup '(lookup both done))
        (setq parse-sexp-lookup-properties t))
      (when (memq setup '(propertize both done))
        (setq syntax-propertize-function (lambda (_ _) nil)))
      (when (eq setup 'done)
        (setq syntax-propertize--done 100))
      (with-syntax-table
          (pcase table
            ('child (make-syntax-table emacs-lisp-mode-syntax-table))
            ('grandchild (make-syntax-table
                          (make-syntax-table emacs-lisp-mode-syntax-table)))
            ('mode emacs-lisp-mode-syntax-table)
            ('standard-child (make-syntax-table)))
        (dolist (re '("\\>" "A\\>" "\\>" "\\<" "\\b" "\\_>" "\\_<" "\\sw" "\\s_"
                      "\\W" "\\s " "[[:word:]]+" "\\_<foo" "bar\\>" "\\w+\\_>"))
          (let (result)
            (dotimes (_ 3)
              (goto-char (point-min))
              (push (re-search-forward re nil t) result))
            (prin1 (list table setup re (nreverse result)
                         (progn (goto-char (point-min)) (looking-at re))))
            (terpri)))))))
