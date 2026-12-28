;;; par-cxhelp1-custom.el --- Customize parity row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(require 'custom)
(require 'seq)
(defgroup cxhelp1 nil "Parity test group." :group 'emacs)
(defface cxhelp1-custom-face '((t (:weight bold))) "Parity test face." :group 'cxhelp1)
(defcustom cxhelp1-custom-value 3 "Parity test value." :type 'integer :group 'cxhelp1)
(customize-variable 'cxhelp1-custom-value)
(with-current-buffer (car (seq-filter (lambda (buffer)
                                          (string-match-p "Customize" (buffer-name buffer)))
                                        (buffer-list)))
  (cxhelp1-help--print-snapshot (buffer-name))
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max))
                 (point))))
(let ((custom-file "/tmp/cxhelp1-custom-save.el")
      (user-init-file "/tmp/cxhelp1-custom-save.el"))
  (with-temp-file custom-file (insert ""))
  (customize-save-variable 'cxhelp1-custom-value 9)
  (with-temp-buffer
    (insert-file-contents custom-file)
    (cxhelp1-help--print-snapshot (buffer-name))
  (princ (format "SAVED=%s\n" (buffer-string)))))

(customize-group 'cxhelp1)
(let ((buffer (seq-find (lambda (b) (string-match-p "Customize" (buffer-name b))) (buffer-list))))
  (with-current-buffer buffer
    (cxhelp1-help--print-snapshot (buffer-name))
  (princ (format "GROUP\n%s\nPOINT=%d\n"
                   (buffer-substring-no-properties (point-min) (point-max)) (point)))))
(customize-face 'cxhelp1-custom-face)
(let ((buffer (seq-find (lambda (b) (string-match-p "Customize" (buffer-name b))) (buffer-list))))
  (with-current-buffer buffer
    (cxhelp1-help--print-snapshot (buffer-name))
  (princ (format "FACE\n%s\nPOINT=%d\n"
                   (buffer-substring-no-properties (point-min) (point-max)) (point)))))
