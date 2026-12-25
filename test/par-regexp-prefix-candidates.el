;;; par-regexp-prefix-candidates.el --- Literal candidate scans -*- lexical-binding: t; -*-

;; Skipped assertions must still be checked at every candidate, including
;; candidates with live syntax properties and candidates after a newline.
(dolist (pattern '("\\_<:name\\_>" "\\_<src_\\(name\\)\\_>"
                   "\\bword\\b" "^prefix" "\\`prefix" "(\\(error\\|warn\\)\\_>"))
  (let ((text "x:name :name! src_name xsrc_name\nword sword\nprefix\n(error! (warn!"))
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert text)
      (goto-char (point-min))
      (let ((case-fold-search nil) matches)
        (while (re-search-forward pattern nil t)
          (push (list (match-beginning 0) (match-end 0)) matches))
        (prin1 (list pattern (nreverse matches)))
        (terpri)))))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "x:name :name :name")
  (put-text-property 1 2 'syntax-table '(1))
  (let ((parse-sexp-lookup-properties t) (case-fold-search t)
        (syntax-propertize-function nil) matches)
    (goto-char (point-min))
    (while (re-search-forward "\\_<:name\\_>" nil t)
      (push (list (match-beginning 0) (match-end 0)) matches))
    (prin1 (list 'properties (nreverse matches)))
    (terpri)))
