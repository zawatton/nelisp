;;; par-cxelisp2-reader-symbol-escape-eof.el --- reader parity -*- lexical-binding: t; -*-
(let ((source "foo\\"))
  (prin1 (condition-case err
             (let* ((result (read-from-string source)))
               (list 'ok (car result) (cdr result)))
           (error (list 'error (car err) (cdr err)))))
  (terpri))
