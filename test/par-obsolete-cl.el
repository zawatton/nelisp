;;; par-obsolete-cl.el --- cl and cdl load as obsolete libraries  -*- lexical-binding: t; -*-
(defun par-said (form)
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
                  nil t nil "--batch" "-Q" "--eval" (prin1-to-string form))
    (prin1 (buffer-string))
    (terpri)))
(princ (format "%S\n" (list (featurep 'cl) (featurep 'cdl) (fboundp 'cdl-get-file))))
(par-said '(progn (require 'cl) (princ (list (featurep 'cl) (fboundp 'incf) (fboundp 'defstruct) (fboundp 'lexical-let) (fboundp 'flet) (fboundp 'first)))))
(par-said '(progn (require 'cdl) (princ (fboundp 'cdl-get-file))))
