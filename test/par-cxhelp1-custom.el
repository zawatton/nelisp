;;; par-cxhelp1-custom.el --- Customize parity row -*- lexical-binding: t; -*-

(require 'custom)
(require 'seq)
(defgroup cxhelp1 nil "Parity test group." :group 'emacs)
(defcustom cxhelp1-custom-value 3 "Parity test value." :type 'integer :group 'cxhelp1)
(customize-variable 'cxhelp1-custom-value)
(with-current-buffer (car (seq-filter (lambda (buffer)
                                          (string-match-p "Customize" (buffer-name buffer)))
                                        (buffer-list)))
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max))
                 (point))))
(let ((custom-file "/tmp/cxhelp1-custom-save.el")
      (user-init-file "/tmp/cxhelp1-custom-save.el"))
  (with-temp-file custom-file (insert ""))
  (customize-save-variable 'cxhelp1-custom-value 9)
  (with-temp-buffer
    (insert-file-contents custom-file)
    (princ (format "SAVED=%s\n" (buffer-string)))))
