;;; par-cxhelp1-menu-widget.el --- Menu/widget parity -*- lexical-binding: t; -*-

(require 'easymenu)
(require 'wid-edit)
(defun cxhelp1-menu-widget-command () (interactive))
(let ((menu (easy-menu-create-menu "CXHelp1" '(["Run" cxhelp1-menu-widget-command t]))))
  (princ (format "MENU=%S\n" menu)))
(with-temp-buffer
  (widget-insert "cx")
  (princ (format "WIDGET=%s\n" (buffer-substring-no-properties (point-min) (point-max))))
  (princ (format "FACES=%S\n" (get-text-property (point-min) 'face))))
