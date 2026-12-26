;;; -*- lexical-binding: t; -*-
(defun par-cxpkg1--find-defun (form name)
  (cond
   ((and (memq (car-safe form) '(defun defsubst)) (eq (cadr form) name)) form)
   ((consp form)
    (or (par-cxpkg1--find-defun (car form) name)
        (par-cxpkg1--find-defun (cdr form) name)))))
(when (boundp 'nelisp--current-buffer)
  (let ((root (expand-file-name ".." (file-name-directory load-file-name))) form)
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "packages/emacs-lib-core/src/emacs-files-gnu.el" root))
      (goto-char (point-min))
      (let ((lexical-binding t))
        (while (condition-case nil (setq form (read (current-buffer))) (end-of-file nil))
          (dolist (name '(temporary-file-directory make-nearby-temp-file))
            (let ((definition (par-cxpkg1--find-defun form name)))
              (when definition (eval definition t)))))))))
(setq exec-path (split-string (getenv "PATH") path-separator t))
(require 'tramp)
(add-to-list 'tramp-methods
             '("mock" (tramp-login-program "sh") (tramp-login-args (("-i")))
               (tramp-direct-async ("-c")) (tramp-remote-shell "/bin/sh")
               (tramp-remote-shell-args ("-c")) (tramp-connection-timeout 10)))
(add-to-list 'tramp-default-host-alist `("\\`mock\\'" nil ,(system-name)))
(let ((default-directory "/mock::/") (inhibit-message t))
  (prin1 (string-suffix-p "/tmp" (file-local-name (temporary-file-directory))))
  (terpri))
