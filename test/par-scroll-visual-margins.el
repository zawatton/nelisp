;;; par-scroll-visual-margins.el --- Navigation fixture with visual modes -*- lexical-binding: t; -*-

(setq scroll-conservatively 101
      scroll-preserve-screen-position 1
      scroll-margin 3
      display-line-numbers-type 'visual)
(global-display-line-numbers-mode 1)
(global-visual-line-mode 1)

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name))))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert-file-contents fixture)
      (emacs-lisp-mode)
      (dolist (margin '(0 12))
        (set-window-margins nil nil margin)
        (dolist (command '(scroll-up-command scroll-down-command))
          (let ((last-command nil)
                (this-command command)
                (up (eq command 'scroll-up-command))
                trace)
            (goto-char (if up (point-min) (point-max)))
            (if up (set-window-start nil (point-min)) (recenter -1))
            (push (list (point) (window-start)) trace)
            (dotimes (_ 20)
              (call-interactively command)
              (setq last-command this-command)
              (push (list (point) (window-start)) trace))
            (prin1 (cons (list margin command) (nreverse trace)))
            (terpri)))))))
