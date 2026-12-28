;;; par-cxsym1-getenv-interactive.el --- getenv interactive parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(let ((form (interactive-form 'getenv)))
  (prin1 (list (commandp 'getenv)
               (and (string-match-p "read-envvar-name" (prin1-to-string form)) t)
               (and (string-match-p "Get environment variable: "
                                    (prin1-to-string form)) t))))
(terpri)
