;;; par-cxhelp1-key.el --- Key help comparison row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(defun cxhelp1-key-command () (interactive))
(define-key global-map (kbd "C-c z") 'cxhelp1-key-command)
(describe-key (kbd "C-c z"))
(cxhelp1-help--print-snapshot "*Help*")
(with-current-buffer "*Help*"
  (princ (format "%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max))
                 (point))))
(princ (format "WHERE=%S\n" (where-is-internal 'cxhelp1-key-command nil t)))
(princ (format "WHERE-COMMAND=%S\n" (where-is 'cxhelp1-key-command)))
(describe-key-briefly (kbd "C-c z"))
(princ (format "BRIEF=%s\n" (current-message)))

(describe-key (kbd "C-h C-h"))
(cxhelp1-help--print-snapshot "*Help*")
(with-current-buffer "*Help*"
  (princ (format "HELP-HELP\n%s\n" (buffer-substring-no-properties (point-min) (point-max)))))
