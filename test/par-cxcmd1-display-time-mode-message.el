;; -*- lexical-binding: t; -*-
(when (and (fboundp 'nelisp-ec-match-data) load-file-name)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-time.el"
                           (file-name-directory load-file-name)) nil t))
(when (get-buffer "*Messages*")
  (with-current-buffer "*Messages*"
    (let ((inhibit-read-only t)) (erase-buffer))))
(let ((inhibit-message nil))
  (call-interactively 'display-time-mode))
(princ (format "MODE=%S MESSAGE=%S\n" display-time-mode (current-message)))
(display-time-mode -1)
