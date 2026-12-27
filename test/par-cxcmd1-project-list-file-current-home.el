;; -*- lexical-binding: t; -*-
(require 'project)
(when (fboundp 'nelisp-ec-buffer-p)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el"
                       (file-name-directory load-file-name)))
    (re-search-forward "^(defun nemacs-runtime-dump-reinit--reset-project-list-file")
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t))
  (nemacs-runtime-dump-reinit--reset-project-list-file))
(princ (format "matches-current-home=%S\n"
               (equal (expand-file-name project-list-file)
                      (expand-file-name
                       (file-relative-name
                        (eval (car (get 'project-list-file 'standard-value)))
                        "~")))))
