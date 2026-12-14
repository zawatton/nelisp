;;; par-kbdloop1.el --- keyboard loop hook and direct-call semantics -*- lexical-binding: t; -*-

(defvar par-kbdloop1-log nil)

(defun par-kbdloop1-pre-local-a () (push 'pre-local-a par-kbdloop1-log))
(defun par-kbdloop1-pre-global-a () (push 'pre-global-a par-kbdloop1-log))
(defun par-kbdloop1-pre-local-b () (push 'pre-local-b par-kbdloop1-log))
(defun par-kbdloop1-pre-global-b () (push 'pre-global-b par-kbdloop1-log))
(defun par-kbdloop1-post-local-a () (push 'post-local-a par-kbdloop1-log))
(defun par-kbdloop1-post-global-a () (push 'post-global-a par-kbdloop1-log))
(defun par-kbdloop1-post-local-b () (push 'post-local-b par-kbdloop1-log))
(defun par-kbdloop1-post-global-b () (push 'post-global-b par-kbdloop1-log))
(defun par-kbdloop1-pre-error-before () (push 'before-error par-kbdloop1-log))
(defun par-kbdloop1-pre-error () (signal 'error '(hook-error)))
(defun par-kbdloop1-pre-error-after () (push 'after-error par-kbdloop1-log))

(prin1 (let ((old-pre (default-value 'pre-command-hook))
      (old-post (default-value 'post-command-hook))
      (map (make-sparse-keymap))
      (buffer (generate-new-buffer " *par-kbdloop1*"))
      (par-kbdloop1-log nil)
      ordinary error-result)
  (unwind-protect
      (progn
        (define-key map "a" #'self-insert-command)
        (set-default 'pre-command-hook
                     '(par-kbdloop1-pre-global-a t par-kbdloop1-pre-global-b))
        (set-default 'post-command-hook
                     '(par-kbdloop1-post-global-a t par-kbdloop1-post-global-b))
        (save-window-excursion
          (switch-to-buffer buffer)
          (use-local-map map)
          (set (make-local-variable 'pre-command-hook)
               '(par-kbdloop1-pre-local-a t par-kbdloop1-pre-local-b))
          (set (make-local-variable 'post-command-hook)
               '(par-kbdloop1-post-local-a t par-kbdloop1-post-local-b))
          (execute-kbd-macro "a")
          (setq ordinary
                (list (buffer-string) (nreverse par-kbdloop1-log)
                      (eq last-command 'self-insert-command)))
          (setq par-kbdloop1-log nil)
          (set 'pre-command-hook
               '(par-kbdloop1-pre-error-before
                 par-kbdloop1-pre-error
                 par-kbdloop1-pre-error-after))
          (setq error-result
                (condition-case err
                    (progn (execute-kbd-macro "a") 'no-error)
                  (error (car err))))
          (setq error-result (list error-result (nreverse par-kbdloop1-log))))
        (list ordinary error-result))
    (set-default 'pre-command-hook old-pre)
    (set-default 'post-command-hook old-post)
    (when (buffer-live-p buffer) (kill-buffer buffer)))))
