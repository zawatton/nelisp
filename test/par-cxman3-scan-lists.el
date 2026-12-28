;; -*- lexical-binding: t; -*-
(defun cxman3-scan-lists-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a (λ b)) c")
  (prin1 (list (scan-lists 1 1 0) (scan-lists 4 1 0)
               (scan-lists 10 -1 0)
               (cxman3-scan-lists-capture (lambda () (scan-lists "x" 1 0)))
               (cxman3-scan-lists-capture (lambda () (scan-lists 1 1 "x")))))
  (terpri))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a")
  (prin1 (cxman3-scan-lists-capture (lambda () (scan-lists 1 1 0))))
  (terpri))
