;;; -*- lexical-binding: t -*-
;; A keyboard macro is read through `executing-kbd-macro-index'.
(require 'kmacro)
(defvar par-kmi-log nil)
(defun par-kmi-note () (interactive) (push (list executing-kbd-macro-index (and unread-command-events t)) par-kmi-log))
(global-set-key "Z" 'par-kmi-note)
(global-set-key "R" (lambda () (interactive)
                      (push 'enter par-kmi-log)
                      (let ((unread-command-events nil)) (recursive-edit))
                      (push 'left par-kmi-log)))
(global-set-key "X" 'exit-recursive-edit)
(with-temp-buffer
  (set-window-buffer nil (current-buffer))
  (add-hook 'post-command-hook (lambda () (push executing-kbd-macro-index par-kmi-log)))
  (execute-kbd-macro "ZRZXZ")
  (setq post-command-hook nil))
(prin1 (nreverse par-kmi-log)) (terpri)
(setq par-kmi-log nil)
(with-temp-buffer
  (set-window-buffer nil (current-buffer))
  (execute-kbd-macro [?Z ?Z] 2))
(prin1 (nreverse par-kmi-log)) (terpri)
