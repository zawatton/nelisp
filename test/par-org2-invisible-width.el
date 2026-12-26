;;; par-org2-invisible-width.el --- hidden text takes no width in Org tables -*- lexical-binding: t; -*-

(require 'org)
(require 'org-table)
(with-temp-buffer
  (org-mode)
  (insert "| [[file:/tmp/a::*c][desc]] |\n")
  (font-lock-ensure)
  (let ((s (buffer-substring 3 26)))
    (princ (format "%S\n" (list (text-properties-at 0 s) (org-string-width-invisibility-spec))))
    (princ (format "%S %S\n" (org-string-width s) (string-width s))))
  (let ((s (concat "ab" (propertize "cd" 'invisible 'org-link) (propertize "ef" 'invisible t))))
    (princ (format "%S %S\n" (org-string-width s) (string-width s))))
  (org-table-align) (princ (buffer-substring-no-properties (point-min) (point-max))))
(with-temp-buffer
  (insert "ab" (propertize "cdef" 'invisible 'x) (propertize "gh" 'invisible 'y) "ij\nkl")
  (dolist (spec '(t ((x . t)) (x) (y (x . t)) nil))
    (setq buffer-invisibility-spec spec)
    (princ (format "%S %S\n" spec (buffer-text-pixel-size))))
  (setq buffer-invisibility-spec '(x))
  (let ((o (make-overlay 1 3))) (overlay-put o 'invisible t) (princ (format "%S\n" (buffer-text-pixel-size))))
  (erase-buffer)
  (insert (propertize "cdef" 'invisible 'x) "\n" "z")
  (princ (format "%S\n" (buffer-text-pixel-size))))
