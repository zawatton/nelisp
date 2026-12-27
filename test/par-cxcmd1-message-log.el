;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(when (get-buffer "*Messages*")
  (with-current-buffer "*Messages*"
    (let ((inhibit-read-only t)) (erase-buffer))))
(message "cxcmd1 message logged")
(princ (format "MESSAGES=%S\n"
               (and (get-buffer "*Messages*")
                    (with-current-buffer "*Messages*"
                      (split-string (buffer-string) "\n" t)))))
