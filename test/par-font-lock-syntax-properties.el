;;; par-font-lock-syntax-properties.el --- Syntax lookup during highlighting -*- lexical-binding: t; -*-

(require 'org)

(defun par-font-lock-syntax-properties--query ()
  (text-property-not-all (point-min) (point-max) 'syntax-table nil))

(defun par-font-lock-syntax-properties--matcher (_limit)
  (let ((syntax (string-to-syntax "|"))
        (category (make-symbol "syntax-category"))
        (char-property-alias-alist '((face font-lock-face)))
        results)
    (dotimes (_ 3)
      (push (par-font-lock-syntax-properties--query) results))
    (with-silent-modifications
      (put-text-property 2 3 'syntax-table syntax))
    (push (par-font-lock-syntax-properties--query) results)
    (remove-list-of-text-properties 2 3 '(syntax-table))
    (put-text-property 4 5 'category category)
    (dotimes (_ 3)
      (push (par-font-lock-syntax-properties--query) results))
    (put category 'syntax-table syntax)
    (push (par-font-lock-syntax-properties--query) results)
    (save-restriction
      (narrow-to-region 5 (point-max))
      (push (par-font-lock-syntax-properties--query) results))
    (push (par-font-lock-syntax-properties--query) results)
    (prin1 (cons 'syntax-properties (nreverse results)))
    (terpri)
    nil))

(with-temp-buffer
  (insert "日本語 example\n")
  (org-mode)
  (font-lock-set-defaults)
  (let ((font-lock-keywords '(par-font-lock-syntax-properties--matcher))
        (query (symbol-function 'text-property-not-all)))
    (font-lock-fontify-region (point-min) (point-max))
    (let ((restored (eq query (symbol-function 'text-property-not-all))))
      (catch 'stop-fontification
        (let ((font-lock-keywords
               (list (lambda (_limit) (throw 'stop-fontification nil)))))
          (font-lock-fontify-region (point-min) (point-max))))
      (prin1 (list 'query-restored restored
                   (eq query (symbol-function 'text-property-not-all))))
      (terpri))))
