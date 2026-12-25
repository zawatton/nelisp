;;; par-r4-imenu.el --- Backward indexing across large Elisp forms -*- lexical-binding: t; -*-

(require 'imenu)

(let* ((directory (file-name-directory load-file-name))
       (source (expand-file-name "../vendor/emacs-lisp/emacs-lisp/cl-macs.el"
                                 directory)))
  ;; The prefix already loses entries on r76.  Keep the full file as a
  ;; control for the rest of the function and type definitions.
  (dolist (limit '(140000 nil))
    (with-temp-buffer
      (insert-file-contents source)
      (when limit (delete-region limit (point-max)))
      (emacs-lisp-mode)
      (let* ((index (funcall imenu-create-index-function))
             (names (mapcar #'car index)))
        (prin1 (list 'index limit (length names) (car names) (car (last names))))
        (terpri)))))
