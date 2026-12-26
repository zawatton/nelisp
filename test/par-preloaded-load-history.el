;;; par-preloaded-load-history.el --- preloaded files are recorded as installed -*- lexical-binding: t; -*-

;; `load-history' of a preloaded library names the file `load-path' finds.
(dolist (entry '((xref . xref-find-definitions) (project . project-current)
                 (simple . next-line) (files . find-file)))
  (prin1 (list (car entry)
               (equal (symbol-file (cdr entry) 'defun)
                      (locate-library (symbol-name (car entry))))))
  (terpri))
(prin1 (condition-case err (progn (require-with-check 'xref) 'ok) (error (car err))))
(terpri)
(prin1 (condition-case err (progn (require 'eglot) (list (featurep 'eglot) (fboundp 'eglot)))
         (error (car err))))
(terpri)
