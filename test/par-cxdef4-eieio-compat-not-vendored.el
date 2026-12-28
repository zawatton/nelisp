;;; par-cxdef4-eieio-compat-not-vendored.el --- Vendored obsolete libraries -*- lexical-binding: t; -*-
(defun cx4-library-row (name form)
  (princ (format "%s %S\n" name
                 (condition-case err
                     (let ((warning-minimum-level :error)
                          (inhibit-message t) (message-log-max nil))
                       (eval form))
                   (error (list 'error (car err)))))))
(cx4-library-row "eieio compatibility library" '(require 'eieio-compat))
(cx4-library-row "compatibility feature is present" '(featurep 'eieio-compat))
(cx4-library-row "package extras library" '(require 'package-x))
(cx4-library-row "unknown library errors" '(require 'cxdef4-no-such-library))
;;; par-cxdef4-eieio-compat-not-vendored.el ends here
