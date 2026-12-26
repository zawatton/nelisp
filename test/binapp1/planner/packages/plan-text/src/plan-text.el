;;; plan-text.el --- Text layout, a package of the application test -*- lexical-binding: t; -*-

(defun plan-text-title (name)
  "Return the underlined title of the plan NAME."
  (let ((title (concat "Plan " name)))
    (concat title "\n" (make-string (string-width title) ?=) "\n")))

(defun plan-text-row (title hours)
  "Return a line with TITLE and HOURS."
  (format "%s%s%5.1f h\n" title (make-string (- 24 (string-width title)) ?.) hours))

(provide 'plan-text)
