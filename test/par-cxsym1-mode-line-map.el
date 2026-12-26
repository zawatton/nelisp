;;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name)) nil t)
(dolist (symbol (quote (mode-line-major-mode-keymap mode-line-mode-menu)))
  (let ((printed (prin1-to-string (default-value symbol))))
    (prin1 (replace-regexp-in-string ":filter #\\[.*" ":filter <function>" printed))
    (terpri)))
(terpri)
(let ((table (default-value (quote local-abbrev-table))) names)
  (mapatoms (lambda (symbol) (push (symbol-name symbol) names)) table)
  (prin1 (list (abbrev-table-p table) (obarrayp table)
               (sort names (function string<))))
  (terpri))
