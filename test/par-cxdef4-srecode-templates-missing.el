;;; par-cxdef4-srecode-templates-missing.el --- SRecode template lookup -*- lexical-binding: t; -*-
(defun cx4-srecode-row (name thunk)
  (princ (format "%s %S\n" name
                 (condition-case err (funcall thunk)
                   (error (list 'error (car err)))))))
(cx4-srecode-row "SRecode loader" (lambda () (require 'srecode/find)))
(cx4-srecode-row "template mode lookup" (lambda ()
  (srecode-load-tables-for-mode 'srecode-template-mode)))
(cx4-srecode-row "Emacs Lisp mode table" (lambda ()
  (srecode-load-tables-for-mode 'emacs-lisp-mode)
  (not (null (srecode-get-mode-table 'emacs-lisp-mode)))))
(cx4-srecode-row "C mode table" (lambda ()
  (srecode-load-tables-for-mode 'c-mode)
  (not (null (srecode-get-mode-table 'c-mode)))))
(cx4-srecode-row "unknown SRecode library" (lambda () (require 'srecode/no-such-table)))
;;; par-cxdef4-srecode-templates-missing.el ends here
