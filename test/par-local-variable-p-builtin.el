;;; -*- lexical-binding: t -*-
(with-temp-buffer
  (dolist (v '(buffer-auto-save-file-format buffer-auto-save-file-name
               buffer-backed-up buffer-display-count buffer-display-time
               buffer-file-format buffer-file-name buffer-file-truename
               buffer-invisibility-spec buffer-read-only buffer-saved-size
               buffer-undo-list default-directory enable-multibyte-characters
               local-minor-modes major-mode mark-active mode-name
               point-before-scroll fill-column case-fold-search tab-width))
    (prin1 (list v (local-variable-p v) (local-variable-if-set-p v)))
    (terpri)))
