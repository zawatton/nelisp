;;; par-window-argument.el --- window functions check their window -*- lexical-binding: t; -*-

(dolist (form '((set-window-start t 1) (set-window-start 0 1)
                (set-window-vscroll t 0) (window-vscroll t)
                (combine-windows t t) (combine-windows nil nil)
                (coordinates-in-window-p t t) (coordinates-in-window-p '(0 . 0) 0)
                (set-window-display-table t nil) (set-window-display-table 0 t)
                (delete-other-windows-internal t) (delete-window-internal t)
                (delete-window-internal 0) (window-scroll-bar-height t)
                (window-scroll-bar-height)))
  (prin1 (cons form (condition-case err (list 'ok (eval form t)) (error err))))
  (terpri))
