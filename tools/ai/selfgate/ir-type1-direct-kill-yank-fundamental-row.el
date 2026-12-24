;;; ir-type1-direct-kill-yank-fundamental-row.el --- Measure a direct edit -*- lexical-binding: t; -*-

(require 'type1-direct-edit-row
         (expand-file-name "type1-direct-edit-row.el" (file-name-directory load-file-name)))

(defun selfgate-type1-direct-kill-yank-fundamental (n)
  (selfgate-type1-direct-edit n 'fundamental-mode 'kill-yank))
