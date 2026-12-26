;;; par-cxelisp2-reader-dotted-eof.el --- reader parity -*- lexical-binding: t; -*-
(let ((source "(a .)"))
  (prin1 (condition-case err
             (let* ((result (read-from-string source)))
               (list 'ok (car result) (cdr result)))
           (error (list 'error (car err) (cdr err)))))
  (terpri))
