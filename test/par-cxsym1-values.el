;;; par-cxsym1-values.el --- C variable metadata parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(let ((symbol 'values))
  (prin1 (list (boundp symbol)
               (special-variable-p symbol)
               (default-value symbol)
               (and (get symbol 'variable-documentation) t)))
  (terpri))
