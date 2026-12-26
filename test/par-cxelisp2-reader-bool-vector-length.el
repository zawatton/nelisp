;;; par-cxelisp2-reader-bool-vector-length.el --- reader parity -*- lexical-binding: t; -*-
(let ((source "#&8\"\\377\\000\\377\""))
  (prin1 (condition-case err
             (let* ((result (read-from-string source)))
               (list 'ok (car result) (cdr result)))
           (error (list 'error (car err) (cdr err)))))
  (terpri))
