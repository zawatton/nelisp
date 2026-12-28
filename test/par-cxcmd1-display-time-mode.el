;; -*- lexical-binding: t; -*-
(when (and (fboundp 'nelisp-ec-match-data) load-file-name)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-time.el"
                           (file-name-directory load-file-name)) nil t))
(let ((inhibit-message t) (result nil))
  (setq result
        (condition-case err
            (progn (call-interactively 'display-time-mode) 'ok)
          (error (list 'error (error-message-string err)))))
  (when (and (boundp 'display-time-mode) display-time-mode)
    (display-time-mode -1))
  (princ (format "display-time=%S\n" result)))
