;;; par-cxsym1-throw-error.el --- throw wrong-arity error parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(prin1 (condition-case err
           (funcall #'throw 'cxsym1-tag)
         (wrong-number-of-arguments (list (car err) (cadr err)))))
(terpri)
