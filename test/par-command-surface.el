;;; par-command-surface.el --- Public M-x names and autoloads -*- lexical-binding: t; -*-

(let ((vendor (or (getenv "NELISP_GNU_LISP")
                  (expand-file-name "vendor/emacs-lisp" default-directory))))
  (when (file-directory-p vendor)
    (add-to-list 'load-path vendor)))
(when (fboundp 'emacs-init-load-command-features)
  (emacs-init-load-command-features))
(when (fboundp 'emacs-init--load-vendor-autoloads)
  (emacs-init--load-vendor-autoloads))
(prin1 (list 'next-line
             (commandp 'next-line)
             (commandp 'emacs-edit-next-line)
             (commandp 'previous-line)
             (commandp 'emacs-edit-previous-line)))
(terpri)
(prin1 (list 'gnu-autoloads
             (commandp 'backward-delete-char)
             (commandp 'customize-variable)
             (commandp 'command-apropos)
             (commandp 'edebug-defun)
             (commandp 'ffap)))
(terpri)
