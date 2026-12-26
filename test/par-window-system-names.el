;;; par-window-system-names.el --- a batch session has no window-system names  -*- lexical-binding: t; -*-
(defun par-window-names ()
  (mapcar (lambda (name) (list name (fboundp name) (boundp name)))
          '(x-create-frame x-display-pixel-width x-display-planes x-list-fonts
            x-file-dialog x-display-name x-colors x-gtk-use-system-tooltips
            haiku-use-system-tooltips pgtk-own-selection-internal xw-color-values
            x-popup-menu)))
(princ (format "%S\n" (par-window-names)))
(dolist (library '("term/x-win" "term/pc-win" "term/ns-win" "term/haiku-win" "term/pgtk-win"))
  (princ (format "%s %s\n" library
                 (condition-case err (progn (load library nil t) "loaded")
                   (error (replace-regexp-in-string
                           (regexp-quote invocation-name) "emacs"
                           (error-message-string err) t t))))))
(princ (format "%S\n" (par-window-names)))
