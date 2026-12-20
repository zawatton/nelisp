;;; tall-ink.el --- Where the letters of taller rows are drawn -*- lexical-binding: t; -*-

;; Draws rows with enlarged text and saves a picture of the frame as
;; $WL_OUT.png.  WL_OUT gets the edges of the text area and DONE.

;;; Code:

(defun tall-ink-shot ()
  (call-process "import" nil nil nil "-window" "root" (concat (getenv "WL_OUT") ".png"))
  (write-region (format "%S\nDONE\n" (window-inside-pixel-edges)) nil (getenv "WL_OUT"))
  (kill-emacs 0))
(run-with-timer 1 nil
  (lambda ()
    (menu-bar-mode -1) (tool-bar-mode -1) (blink-cursor-mode -1)
    (switch-to-buffer (get-buffer-create "ink"))
    (setq cursor-type nil)
    (dolist (line '(("HHHH") ("HHHH" . 1.5) ("HHHH") ("HHHH" . 2.0) ("HHHH" . 1.2)
                    ("HH日本" . 1.5) ("日本" . 2.0) ("HHHH" . 0.8) ("HHHH")))
      (insert (propertize (car line) 'face (and (cdr line) (list :height (cdr line)))) "\n")
      ;; Small text beside large text stands on the same baseline.
      (when (cdr line)
        (insert "HH" (propertize (car line) 'face (list :height (cdr line))) "HH\n")))
    (goto-char (point-max))
    (redisplay t)
    (run-with-timer 1 nil #'tall-ink-shot)))

;;; tall-ink.el ends here
