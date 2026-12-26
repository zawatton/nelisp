;;; -*- lexical-binding: t; -*-
(unless (and (local-variable-if-set-p 'major-mode--suspended)
             (get 'major-mode--suspended 'permanent-local))
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-vars.el"
                          (file-name-directory load-file-name)) nil t))
(with-temp-buffer
  (prin1 (list (local-variable-if-set-p 'major-mode--suspended)
               (get 'major-mode--suspended 'permanent-local)))
  (terpri))
