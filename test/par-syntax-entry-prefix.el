;;; par-syntax-entry-prefix.el --- Lisp motion over an expression prefix -*- lexical-binding: t; -*-

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents fixture)
    (emacs-lisp-mode)
    (goto-char 7581)
    (let ((prefix (char-before)))
      (backward-prefix-chars)
      (prin1 (list 'backward-prefix 7581 prefix (point)))
      (terpri))))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "\\'x")
  (goto-char 3)
  (backward-prefix-chars)
  (prin1 (list 'escaped-prefix (point)))
  (terpri))

(with-temp-buffer
  (emacs-lisp-mode)
  (setq-local syntax-propertize-function nil)
  (insert "~x")
  (put-text-property 1 2 'syntax-table (string-to-syntax "'"))
  (let ((parse-sexp-lookup-properties t))
    (goto-char 2)
    (backward-prefix-chars)
    (prin1 (list 'property-prefix (point)))
    (terpri)))

(with-temp-buffer
  (emacs-lisp-mode)
  (setq-local syntax-propertize-function nil)
  (insert "\\'x")
  (put-text-property 1 2 'syntax-table (string-to-syntax "'"))
  (let ((parse-sexp-lookup-properties t))
    (goto-char 3)
    (backward-prefix-chars)
    (prin1 (list 'property-overrides-escape (point)))
    (terpri)))
