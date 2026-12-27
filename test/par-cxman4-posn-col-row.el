;;; par-cxman4-posn-col-row.el --- no-window position coordinate parity -*- lexical-binding: t; -*-
(defun cxman4-posn-capture (&rest args)
  (condition-case err (apply #'posn-col-row args)
    (error (list (car err) (cdr err)))))
(prin1 (list (posn-col-row nil)
             (posn-col-row '(nil nil (18 . 24)) t)
             (cxman4-posn-capture 17)))
(terpri)
