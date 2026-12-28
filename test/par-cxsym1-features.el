;;; par-cxsym1-features.el --- GNU features variable metadata -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(let ((symbol 'features))
  (prin1 (list (boundp symbol)
               (special-variable-p symbol)
               (and (get symbol 'variable-documentation) t)))
  (terpri))
