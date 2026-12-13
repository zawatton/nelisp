;;; par-scroll-owner-settings.el --- Consecutive scrolls with visual minor modes -*- lexical-binding: t; -*-

(setq scroll-step 1
      scroll-conservatively 101
      scroll-preserve-screen-position 1
      scroll-margin 3
      display-line-numbers-type 'visual)
(global-display-line-numbers-mode 1)
(global-visual-line-mode 1)

(save-window-excursion
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    ;; Apply the globalized modes through the ordinary major mode hook.
    (text-mode)
    (prin1 (list 'modes visual-line-mode word-wrap display-line-numbers))
    (terpri)
    (dotimes (i 400)
      (insert (format "%03d: " i))
      (pcase (% i 4)
        (0 (insert (make-string 74 ?x) " 語a"
                   (make-string 72 ?y) "\t" (make-string 70 ?z) "\t"))
        (1 (insert (make-string 70 ?x) "\t" (make-string 70 ?y)
                   "\t" (make-string 75 ?z)))
        (2 (insert "short"))
        (3 (insert (make-string 74 ?語))))
      (insert "\n"))
    (dolist (command '(scroll-up-command scroll-down-command))
      (let ((last-command nil)
            (this-command command)
            (up (eq command 'scroll-up-command)))
        (goto-char (if up (point-min) (point-max)))
        (if up
            (set-window-start nil (point-min))
          (recenter -1))
        (dotimes (i 20)
          (call-interactively command)
          (setq last-command this-command)
          (when (memq i '(0 1 19))
            (prin1 (list command (1+ i) (point) (window-start)))
            (terpri)))))))
