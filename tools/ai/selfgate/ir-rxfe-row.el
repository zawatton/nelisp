;;; ir-rxfe-row.el --- Cold Elisp fontification -*- lexical-binding: t; -*-

(defun selfgate-rxfe (n)
  "Initialize Elisp mode and fontify the first 200 lines N times."
  (dotimes (_ n)
    (require 'lisp-mode)
    (with-temp-buffer
      (insert-file-contents "vendor/emacs-lisp/subr.el")
      (emacs-lisp-mode)
      (goto-char (point-min))
      (forward-line 199)
      (font-lock-ensure (point-min) (line-end-position))
      (unless (eq (get-text-property 1 'face) 'font-lock-comment-delimiter-face)
        (error "Elisp header was not fontified"))))
  (princ "IR-ROW-COMPLETE\n"))
