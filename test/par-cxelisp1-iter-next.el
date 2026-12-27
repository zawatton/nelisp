;;; par-cxelisp1-iter-next.el --- iterator API parity -*- lexical-binding: t; -*-
(require 'generator)
(defun cxelisp-iter-next-call (return-value yield-result)
  (let (received)
    (condition-case err
        (let ((result (iter-next (lambda (&rest args) (setq received args) return-value) yield-result)))
          (list 'ok result received))
      (error (list 'error (car err) (cdr err) received)))))
(dolist (case '((1 nil) (1 t) (nil nil) ("x" "sent") ([1 2] 0)
                ((a . b) :value) (42 nil) (0 9) (t :token) ("" nil)
                ((1 2 3) :yield) (symbol nil)))
  (prin1 (list case (cxelisp-iter-next-call (car case) (cadr case))))
  (terpri))
