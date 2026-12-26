;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-process.el"
                          (file-name-directory load-file-name)) nil t))
(with-temp-buffer
  (insert "b\na\n")
  (set-match-data nil)
  (let ((rc (call-process-region (point-min) (point-max) "sort" nil t nil)))
    (princ (format "text=%S match=%S rc=%S\n"
                   (buffer-substring-no-properties (point-min) (point-max))
                   (match-data t) rc))))
