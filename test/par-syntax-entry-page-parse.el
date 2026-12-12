;;; par-syntax-entry-page-parse.el --- Syntax scanning across buffer slices -*- lexical-binding: t; -*-

(defun par-syntax-entry-page-result (name from)
  (let ((state (parse-partial-sexp from (point-max) nil nil nil t)))
    (prin1 (list name (point) (nth 3 state) (nth 4 state) (nth 8 state)))
    (terpri)))

(with-temp-buffer
  (emacs-lisp-mode)
  (set-syntax-table (copy-syntax-table))
  (modify-syntax-entry ?/ ". 14")
  (modify-syntax-entry ?* ". 23")
  (insert (make-string 2047 ?\s) "/*" (make-string 3000 ?x) "*/" (make-string 33000 ?\s))
  (par-syntax-entry-page-result 'split-delimiter (point-min)))

(with-temp-buffer
  (emacs-lisp-mode)
  (setq-local syntax-propertize-function nil)
  (insert "outside\n" (make-string 2048 ?é) "~" (make-string 3000 ?x) "\n")
  (let ((opener (- (point-max) 3002)))
    (insert (make-string 33000 ?\s))
    (put-text-property opener (1+ opener) 'syntax-table (string-to-syntax "<"))
    (narrow-to-region 9 (point-max))
    (let ((parse-sexp-lookup-properties t))
      (par-syntax-entry-page-result 'narrowed-property (point-min)))))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "; " (make-string 2050 ?é) "\n" (make-string 3000 ?x))
  (goto-char (point-min))
  (prin1 (list 'forward-line-comment (forward-comment 1) (point)))
  (terpri))
