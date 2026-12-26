;; -*- lexical-binding: t; -*-
(defun cxman3-scan-sexps-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a (λ b)) c")
  (prin1 (list (scan-sexps 1 1) (scan-sexps 4 1) (scan-sexps 10 -1)
               (scan-sexps 1 0)
               (cxman3-scan-sexps-capture (lambda () (scan-sexps "x" 1)))
               (cxman3-scan-sexps-capture (lambda () (scan-sexps 1 "x")))
               (cxman3-scan-sexps-capture (lambda () (scan-sexps 1)))))
  (terpri))
(with-temp-buffer
  (insert "(a")
  (prin1 (cxman3-scan-sexps-capture (lambda () (scan-sexps 1 1))))
  (terpri))
