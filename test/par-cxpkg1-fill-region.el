;;; -*- lexical-binding: t; -*-
(unless (fboundp 'fill-region)
  (load (expand-file-name
         "../packages/emacs-lib-core/src/emacs-textmodes-stub.el"
         (file-name-directory load-file-name)) nil t))
(with-temp-buffer
  (insert "This is too long")
  (let ((fill-column 10))
    (fill-region (point-min) (point-max)))
  (prin1 (buffer-string)))
(terpri)
