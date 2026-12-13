;;; setup.el --- Setup for tools/dev/nl-prof.sh -*- lexical-binding: t; -*-
(require 'org)
(require 'org-element)
(defvar study-buffer (generate-new-buffer " *study*"))
(with-current-buffer study-buffer
  (let ((coding-system-for-read 'utf-8-unix))
    (insert-file-contents (getenv "JOURNAL")))
  (org-mode))
