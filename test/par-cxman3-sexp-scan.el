(defun cxman3-sexp-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a (λ b)) c")
  (let ((outer (scan-sexps 1 1))
        (inner (scan-sexps 4 1))
        (reverse (scan-sexps 10 -1)))
    (prin1 (list outer inner reverse
                 (cxman3-sexp-capture (lambda () (scan-sexps "x" 1)))
                 (cxman3-sexp-capture (lambda () (forward-sexp 50)))))
    (terpri)))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a")
  (prin1 (list (cxman3-sexp-capture (lambda () (scan-sexps 1 1)))
               (cxman3-sexp-capture (lambda () (forward-sexp 1)))))
  (terpri))
