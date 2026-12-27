;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-process.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (insert "alpha beta\n")
  (set-match-data '(2 4))
  (goto-char (point-min))
  (let ((rc (call-process-region (point-min) (point-max) "cat" nil t nil)))
    (princ (format "text=%S match=%S rc=%S\n"
                   (buffer-substring-no-properties (point-min) (point-max))
                   (match-data t) rc))))
