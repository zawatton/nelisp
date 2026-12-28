;;; par-cxdef4-public-suffix-list-missing.el --- Public suffix cookie checks -*- lexical-binding: t; -*-
(require 'url-cookie)
(defun cx4-suffix-row (name host)
  (princ (format "%s %S\n" name
                 (condition-case err
                     (let ((inhibit-message t) (message-log-max nil))
                       (url-domsuf-cookie-allowed-p host))
                   (error (list 'error (car err)))))))
(cx4-suffix-row "FSF domain" "fsf.org")
(cx4-suffix-row "ordinary com domain" "example.com")
(cx4-suffix-row "multi-label suffix" "example.co.uk")
(cx4-suffix-row "reject non-string host" nil)
;;; par-cxdef4-public-suffix-list-missing.el ends here
