;;; window-geometry-scroll-fixture.el --- Scroll with buffer decorations -*- lexical-binding: t; -*-

(defun par-window-geometry-scroll (margins tab-line)
  (setq scroll-margin 3
        scroll-conservatively 101
        scroll-preserve-screen-position 1
        scroll-step 1)
  (setq-default line-spacing 1
                tab-line-format (and tab-line '("T"))
                left-margin-width (and margins 2)
                right-margin-width (and margins 2))
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../vendor/emacs-lisp/subr.el"
                       (file-name-directory load-file-name)))
    (set-window-buffer (selected-window) (current-buffer))
    (goto-char (point-min))
    (set-window-start nil 1)
    (prin1 (list 'geometry (window-margins)
                 (window-body-height) (window-tab-line-height)))
    (terpri)
    (let ((last-command nil)
          (this-command 'scroll-up-command))
      (dotimes (step 20)
        (run-hooks 'pre-command-hook)
        (call-interactively this-command)
        (run-hooks 'post-command-hook)
        (setq last-command this-command)
        (prin1 (list (1+ step) (point) (window-start)))
        (terpri)))))
