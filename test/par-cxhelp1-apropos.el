;;; par-cxhelp1-apropos.el --- Apropos parity row -*- lexical-binding: t; -*-

(load-file (expand-file-name "cxhelp1-help-snapshot.el" (file-name-directory load-file-name)))

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))

(defun cxhelp1-apropos-command () "Apropos parity command." (interactive))
(defvar cxhelp1-apropos-variable 2 "Apropos parity variable.")
(apropos-command "^cxhelp1-apropos-command$")
(cxhelp1-help--print-snapshot "*Apropos*")
(with-current-buffer "*Apropos*"
  (princ (format "COMMANDS\n%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
(apropos-variable "^cxhelp1-apropos-variable$")
(cxhelp1-help--print-snapshot "*Apropos*")
(with-current-buffer "*Apropos*"
  (princ (format "VARIABLES\n%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))

(apropos "^cxhelp1-apropos")
(cxhelp1-help--print-snapshot "*Apropos*")
(with-current-buffer "*Apropos*"
  (princ (format "APROPOS\n%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))


(apropos-documentation "Apropos parity command")
(cxhelp1-help--print-snapshot "*Apropos*")
(with-current-buffer "*Apropos*"
  (princ (format "DOCUMENTATION\n%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))

(apropos-library "apropos")
(cxhelp1-help--print-snapshot "*Apropos*")
(with-current-buffer "*Apropos*"
  (princ (format "LIBRARY\n%s\nPOINT=%d\n"
                 (buffer-substring-no-properties (point-min) (point-max)) (point))))
