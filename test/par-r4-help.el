;;; par-r4-help.el --- Help output for fixed definitions -*- lexical-binding: t; -*-

(defun par-r4-help-command (item &optional other)
  "Return ITEM, or OTHER when ITEM is nil.
Use \\[par-r4-help-command] to run this command."
  (interactive "p")
  (or item other))

(defcustom par-r4-help-option '(a b)
  "Example option for `par-r4-help-command'."
  :type '(repeat symbol)
  :group 'editing-basics)

(defun par-r4-help-print (kind)
  (let ((print-escape-newlines t))
    (prin1 (list kind (with-current-buffer "*Help*"
                        (buffer-substring-no-properties (point-min) (point-max))))))
  (terpri))

(let ((map (make-sparse-keymap))
      (help-window-select nil)
      (text-quoting-style 'grave))
  (define-key map (kbd "C-c h") #'par-r4-help-command)
  (with-temp-buffer
    (use-local-map map)
    (describe-function 'par-r4-help-command)
    (par-r4-help-print 'function-help)
    (describe-variable 'par-r4-help-option)
    (par-r4-help-print 'variable)
    (let ((global-map (make-sparse-keymap)))
      (describe-bindings (kbd "C-c")))
    (par-r4-help-print 'bindings)))
