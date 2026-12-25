;;; par-r4-smerge.el --- Match data used to resolve a conflict -*- lexical-binding: t; -*-

(require 'smerge-mode)

(with-temp-buffer
  (insert "a\n<<<<<<< upper\nm\n=======\nl\n>>>>>>> lower\nb\n")
  (goto-char (point-min))
  (let ((found (smerge-find-conflict)))
    (prin1 (list 'find (and found t) (match-beginning 1) (match-end 1)))
    (terpri)
    (when found (goto-char (match-beginning 1))))
  (let ((print-escape-newlines t))
    (prin1 (list 'keep-upper
               (condition-case err
                   (progn (smerge-keep-upper) (buffer-string))
                 (error err)))))
  (terpri))
