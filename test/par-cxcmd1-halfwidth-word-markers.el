;; -*- lexical-binding: t; -*-
(require (quote text-mode))
(when (fboundp (quote nelisp-ec-match-data))
  (defun nelisp--halfwidth-region-marker-compat (original from to &rest args)
    (apply original (if (markerp from) (marker-position from) from)
           (if (markerp to) (marker-position to) to) args))
  (advice-add (quote halfwidth-region) :around
              (quote nelisp--halfwidth-region-marker-compat)))
(with-temp-buffer
  (insert "alpha beta")
  (goto-char (point-min))
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively (quote halfwidth-word)))
  (princ (format "text=%S point=%S error=ok\\n" (buffer-string) (point))))
