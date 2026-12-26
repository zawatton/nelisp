;;; par-cxsym1-princ.el --- princ arity and output parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(prin1 (list (func-arity 'princ)
             (with-temp-buffer
               (let ((value (princ '(a b) (current-buffer))))
                 (list value (buffer-string))))))
(terpri)
