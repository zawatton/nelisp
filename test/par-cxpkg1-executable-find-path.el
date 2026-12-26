;;; -*- lexical-binding: t; -*-
(setq exec-path (split-string (getenv "PATH") path-separator t))
(when (or (not (fboundp 'executable-find))
          (null (executable-find "sh" t)))
  (when (fboundp 'executable-find) (fmakunbound 'executable-find))
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                          (file-name-directory load-file-name)) nil t))
(prin1 (list (and (executable-find "sh" t) t)
             (executable-find "cxpkg1-command-that-does-not-exist" t)))
(terpri)
