;;; par-completion-prefix-scan.el --- Completion prefix lengths -*- lexical-binding: t; -*-
(let ((words '("abcdefghi" "abcdefgxy" "abcdefg" "abcd" "x"))
      (completion-ignore-case nil)
      (completion-regexp-list nil)
      (original (symbol-function 'compare-strings))
      (calls 0) answer)
  (unwind-protect
      (progn
        (fset 'compare-strings
              (lambda (&rest args)
                (setq calls (1+ calls))
                (apply original args)))
        (setq answer (try-completion "" words)))
    (fset 'compare-strings original))
  (prin1 (list 'prefix answer (<= calls 4)
               (try-completion "abcd" '("abcd" "abcd"))
               (all-completions "abcd" words)))
  (terpri))
(let ((completion-ignore-case t)
      (completion-regexp-list '("x$")))
  (prin1 (list 'filtered
               (try-completion "é" '("ÉABCx" "éAbcx" "éABCy"))
               (all-completions "é" '("ÉABCx" "éAbcx" "éABCy"))
               (try-completion "éAbcx" '("éAbcx" "éABCy"))))
  (terpri))
