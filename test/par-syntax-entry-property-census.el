;;; par-syntax-entry-property-census.el --- Syntax inherited from a category -*- lexical-binding: t; -*-

(let ((saved (symbol-plist nil)))
  (unwind-protect
      (with-temp-buffer
        (emacs-lisp-mode)
        (setq-local syntax-propertize-function nil)
        (let ((parse-sexp-lookup-properties t))
          (insert (make-string 1400 ?x))
          (set-text-properties 401 402 '(category nil))
          (prin1 (list (text-properties-at 401)
                       (get-text-property 401 'syntax-table)
                       (car (parse-partial-sexp (point-min) (point-max)))))
          (terpri)
          (put nil 'syntax-table (string-to-syntax "("))
          (prin1 (list (text-properties-at 401)
                       (get-text-property 401 'syntax-table)
                       (car (parse-partial-sexp (point-min) (point-max)))))
          (terpri)))
    (setplist nil saved)))
