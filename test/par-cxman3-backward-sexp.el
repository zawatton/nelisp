;; -*- lexical-binding: t; -*-
(defun cxman3-sexp-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "(a (b c) d) tail")
  (goto-char 1)
  (let ((forward (list (forward-sexp) (point))))
    (let ((backward (list (backward-sexp) (point))))
      (goto-char 1)
      (let ((negative (list (backward-sexp -1) (point))))
        (goto-char (point-max))
        (let ((tail (list (backward-sexp 1) (point))))
          (prin1 (list forward backward negative tail
                       (cxman3-sexp-probe (lambda () (backward-sexp 99)))
                       (cxman3-sexp-probe (lambda () (backward-sexp 'bad)))
                       (cxman3-sexp-probe (lambda () (backward-sexp 1 2)))))
          (terpri))))))
