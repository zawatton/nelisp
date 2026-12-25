;;; par-mode-line-percent.el --- percent constructs at the end of a mode line  -*- lexical-binding: t; -*-

;; A scanner that fails to advance past a construct cut short by the end of
;; the string loops forever, which the row's process timeout reports.

(dolist (format '("-%-" "%" "%-" "%5" "a%-b%l"))
  ;; The internal analysis exists only in our redisplay; GNU just formats.
  (dolist (function '(emacs-redisplay--mode-line-point-codes
                      emacs-redisplay--mode-line-point-codes-cached))
    (when (fboundp function)
      (funcall function format (current-buffer))))
  (format-mode-line format)
  (princ (format "%S done\n" format)))
