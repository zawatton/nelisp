;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-error.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(condition-case err
    (user-error "%s" (propertize "alpha" 'help-key-binding t))
  (user-error (prin1 (error-message-string err))))
(terpri)
