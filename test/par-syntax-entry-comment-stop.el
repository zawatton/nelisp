;;; par-syntax-entry-comment-stop.el --- Syntax properties in comment-stop scans -*- lexical-binding: t; -*-

(defun par-syntax-entry-comment-stop-result (name)
  (let ((case-fold-search t))
    (string-match "\\(a\\)\\(b\\)" "aB")
    (let ((result (parse-partial-sexp (point-min) (point-max) nil nil nil t)))
      (prin1 (list name (point) (nth 4 result) (nth 8 result) (match-data)))
      (terpri))))

(with-temp-buffer
  (emacs-lisp-mode)
  (setq-local syntax-propertize-function nil)
  (insert "outside\n" (make-string 5000 ?\s) "~first\n;fallback\n")
  (let ((pos 5009)
        (parse-sexp-lookup-properties t)
        (descriptor (string-to-syntax "<")))
    (save-restriction
      (narrow-to-region 9 (point-max))
      (par-syntax-entry-comment-stop-result 'ordinary)
      (put-text-property pos (1+ pos) 'syntax-table descriptor)
      (par-syntax-entry-comment-stop-result 'syntax-property)
      (let ((parse-sexp-lookup-properties nil))
        (par-syntax-entry-comment-stop-result 'property-disabled))
      (with-silent-modifications
        (remove-text-properties pos (1+ pos) '(syntax-table nil)))
      (par-syntax-entry-comment-stop-result 'property-removed)
      (let ((table (copy-syntax-table (syntax-table))))
        (modify-syntax-entry ?~ "<" table)
        (with-syntax-table table
          (par-syntax-entry-comment-stop-result 'replacement-table)))
      (par-syntax-entry-comment-stop-result 'restored-table))))
