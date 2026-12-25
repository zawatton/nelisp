;;; ir-rxfo-row.el --- Cold Org fontification -*- lexical-binding: t; -*-

(defun selfgate-rxfo (n)
  "Initialize Org mode and fontify the first 200 synthetic lines N times."
  (let ((temporary-file-directory (file-name-as-directory (getenv "TMPDIR"))))
    (dotimes (_ n)
      (require 'org)
      (with-temp-buffer
        (dotimes (i 24)
          (insert (format "* TODO Heading %d :tag:\nText with *bold* and /italic/ [[https://example.org][link]].\n- list item\n  1. numbered item\n<2026-12-17 Thu>\n#+begin_src emacs-lisp\n(message \"hello\")\n#+end_src\n\n" i)))
        (org-mode)
        (goto-char (point-min))
        (forward-line 199)
        (font-lock-ensure (point-min) (line-end-position))
        (unless (get-text-property 1 'face)
          (error "Org heading was not fontified")))))
  (princ "IR-ROW-COMPLETE\n"))
