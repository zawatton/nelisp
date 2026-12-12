;;; par-replace-narrowed.el --- perform-replace under narrowing -*- lexical-binding: t; -*-

(setq print-escape-newlines t)

(require 'replace)
(dolist (edit '(("defun" "longer" nil)
                ("\\(def\\)un" "\\1" t)
                ("^defun" "root" t)))
  (with-temp-buffer
    (insert "defun: DEFUN defun and defun\ndefun: defun")
    (narrow-to-region 8 37)
    (goto-char (point-min))
    (perform-replace (nth 0 edit) (nth 1 edit) nil (nth 2 edit) nil)
    (let ((bounds (list (point-min) (point-max) (point))))
      (widen)
      (prin1 (list bounds (buffer-string)))
      (terpri))))

(with-temp-buffer
  (insert "outside: test test TEST test: outside")
  (narrow-to-region 10 29)
  (goto-char (point-min))
  (let ((bound (copy-marker 24 t)))
    (re-search-forward "\\(te\\)st" bound)
    (replace-match "pretest" t t)
    (goto-char (match-beginning 0))
    (let ((first (re-search-forward "\\(te\\)st" bound)))
      (replace-match "" t t)
      (prin1 (list first (re-search-forward "\\(te\\)st" bound t)
                   (list (match-beginning 0) (match-end 0) (match-beginning 1) (match-end 1)) (marker-position bound)))))
  (terpri))
