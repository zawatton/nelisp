;;; par-cxsym1-standard-display-table.el --- standard display table default -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(prin1 (default-value 'standard-display-table))
(terpri)
