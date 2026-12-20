;;; mini-window.el --- Height of the mini-window -*- lexical-binding: t -*-
;; Run by run-mini-window.py, which presses the keys and reads the file STATE.
(defvar mini-window-text nil)
(defun mini-window-long () (interactive) (message "%s" (make-string 200 ?m)))
(defun mini-window-short () (interactive) (message "short"))
(defun mini-window-none () (interactive) (ignore))
(defun mini-window-read () (interactive) (read-string "Text: " (make-string 200 ?q)))
(dolist (key '((f5 . mini-window-long) (f6 . mini-window-short)
               (f7 . mini-window-none) (f8 . mini-window-read)))
  (global-set-key (vector (car key)) (cdr key)))
(run-with-timer 170 nil (lambda () (kill-emacs 1)))
(run-with-timer 2 nil
  (lambda ()
    (setq resize-mini-windows (intern (getenv "POLICY")))
    (blink-cursor-mode -1) (switch-to-buffer "one") (insert "one\n")
    (switch-to-buffer "two") (insert "two\ntwo\ntwo\n") (goto-char 1)
    (setq mini-window-text (selected-window))
    (run-with-timer 0.2 0.1
      (lambda ()
        (write-region
         (format "%d %d %s" (window-total-height (minibuffer-window)) (minibuffer-depth)
                 (buffer-name (window-buffer mini-window-text)))
         nil (getenv "STATE") nil 'silent)))))
