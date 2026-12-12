;;; par-kbd-macro-keymap-change.el --- Keymaps change during macro playback -*- lexical-binding: t; -*-

(defun par-kbd-macro-keymap-change--new ()
  (interactive)
  (insert "B"))

(defun par-kbd-macro-keymap-change--old ()
  (interactive)
  (insert "A"))

(defun par-kbd-macro-keymap-change--rebind ()
  (interactive)
  (define-key (current-local-map) "a" #'par-kbd-macro-keymap-change--new))

(defun par-kbd-macro-keymap-change--before-read (&rest _))

(defvar par-kbd-macro-keymap-change--filtered nil)

(defun par-kbd-macro-keymap-change--flip ()
  (interactive)
  (insert "F")
  (setq par-kbd-macro-keymap-change--filtered t))

(defun par-kbd-macro-keymap-change--filter (command)
  (if par-kbd-macro-keymap-change--filtered
      #'par-kbd-macro-keymap-change--new
    command))

(save-window-excursion
  (let ((buffer (generate-new-buffer " *par-kbd-keymap*")))
    (unwind-protect
        (progn
          (switch-to-buffer buffer)
          (use-local-map (make-sparse-keymap))
          (define-key (current-local-map) "a" #'par-kbd-macro-keymap-change--old)
          (define-key (current-local-map) "b" #'par-kbd-macro-keymap-change--rebind)
          (advice-add 'read-key-sequence-vector :before
                      #'par-kbd-macro-keymap-change--before-read)
          (unwind-protect
              (execute-kbd-macro "aabaa")
            (advice-remove 'read-key-sequence-vector
                           #'par-kbd-macro-keymap-change--before-read))
          (prin1 (list 'rebind (buffer-string) (point))) (terpri)
          (erase-buffer)
          (define-key (current-local-map) "a"
                      '(menu-item "Dynamic" par-kbd-macro-keymap-change--flip
                        :filter par-kbd-macro-keymap-change--filter))
          (let ((par-kbd-macro-keymap-change--filtered nil))
            (execute-kbd-macro "aaa"))
          (prin1 (list 'filter (buffer-string) (point))) (terpri))
      (kill-buffer buffer))))
