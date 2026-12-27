;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-load.el"
                               (file-name-directory load-file-name))))
(when (get-buffer "*Messages*")
  (with-current-buffer "*Messages*"
    (let ((inhibit-read-only t)) (erase-buffer))))
(let ((fixture (expand-file-name "cxcmd1-load-message-fixture.eld"
                                 (file-name-directory load-file-name))))
  (load-file fixture)
  (princ (format "MESSAGES=%S\n"
                 (mapcar (lambda (line)
                           (replace-regexp-in-string (regexp-quote fixture)
                                                     "fixture.eld" line t t))
                         (split-string
                          (with-current-buffer "*Messages*" (buffer-string))
                          "\n" t)))))
