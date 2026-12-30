;; -*- lexical-binding: t -*-
;; Options computed from the user's directory when their library is loaded must not name the HOME of the image build.
(require 'project) (require 'calc) (require 'ielm) (require 'abbrev)
(dolist (s '(project-list-file calc-settings-file ielm-history-file-name abbrev-file-name user-emacs-directory))
  (princ (format "%s %S\n" s (symbol-value s))))
(let ((project-list-file project-list-file) (d (expand-file-name "p/" (make-temp-file "hs" t))))
  (make-directory user-emacs-directory t) (make-directory d t)
  (project-remember-project (cons 'transient d))
  (princ (format "saved %S\n" (file-exists-p (expand-file-name "~/.emacs.d/projects.eld")))))
