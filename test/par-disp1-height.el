;;; par-disp1-height.el --- window body height -*- lexical-binding: t; -*-
(defun p-h (l) (princ (format "%s %S %S %S %S %S %S\n" l (window-body-height) (window-total-height) (window-header-line-height) (window-tab-line-height) (window-mode-line-height) (window-text-height))))
(p-h "none")
(setq header-line-format "H") (p-h "header")
(setq tab-line-format '("T")) (p-h "both")
(setq header-line-format nil) (p-h "tab")
(with-temp-buffer (setq tab-line-format "x" header-line-format "y") (set-window-buffer nil (current-buffer)) (p-h "temp") (setq mode-line-format nil) (p-h "nomode"))
(set-window-parameter nil 'tab-line-format 'none) (p-h "param")
