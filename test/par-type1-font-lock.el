;;; par-type1-font-lock.el --- Visible Font Lock after typing -*- lexical-binding: t; -*-

(defun par-type1-font-lock-case (name active)
  (with-temp-buffer
    (emacs-lisp-mode)
    (rename-buffer "type1-font-lock-parity" t)
    (insert ";; typing")
    (let ((noninteractive nil)) (font-lock-mode (if active 1 -1)))
    (when active (font-lock-ensure))
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (let ((last-command-event ?x) (current-prefix-arg nil) (prefix-arg nil))
      (self-insert-command 1)
      (command-execute 'self-insert-command))
    (when active (font-lock-ensure))
    (prin1 (list name (buffer-string) (point) (nth 4 (syntax-ppss))
                 (get-text-property (1- (point)) 'face)
                 (consp buffer-undo-list)))
    (terpri)))

(par-type1-font-lock-case 'font-lock-enabled t)
(par-type1-font-lock-case 'font-lock-disabled nil)
