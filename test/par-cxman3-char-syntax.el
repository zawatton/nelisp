;; -*- lexical-binding: t; -*-
(defun cxman3-syntax-char-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (prin1 (list (char-syntax ?a)
               (char-syntax ? )
               (char-syntax ?\()
               (char-syntax ?λ)
               (cxman3-syntax-char-probe (lambda () (char-syntax nil)))
               (cxman3-syntax-char-probe (lambda () (char-syntax 0)))
               (cxman3-syntax-char-probe (lambda () (char-syntax ?a nil)))))
  (terpri))
