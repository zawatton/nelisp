;;; par-startup-command-filter.el --- Startup command visibility -*- lexical-binding: t; -*-
(require 'cl-lib)
;; GNU has no app assembly. Exercise the same filtering definition there,
;; with the host equivalent of the private callable constructor.
(unless (fboundp 'emacs-init--hide-internal-commands)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-init.el"
                                (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (re-search-forward "^(defun emacs-init--hide-internal-commands ")
      (beginning-of-line)
      (eval (read (current-buffer)) t)))
  (defun emacs-init--noninteractive-function (fn) (apply-partially fn)))
(defvar emacs-init--internal-command-prefixes)
(defvar emacs-init--internal-command-names)
(let* ((emacs-init--internal-command-prefixes '("guitimer-private-" "guitimer-private-a"))
       (emacs-init--internal-command-names '(guitimer-explicit))
       (completion-ignore-case t)
       (completion-regexp-list '("DOES-NOT-MATCH"))
       (private (byte-compile (lambda (x) (interactive "p") (+ x 1)))))
  (unwind-protect
      (progn
        (dolist (name '(guitimer-private-a guitimer-private-alias guitimer-explicit
                       GUITIMER-private-upper guitimer-public))
          (fset name private))
        (fset 'guitimer-private-helper (lambda () 7))
        (emacs-init--hide-internal-commands)
        (emacs-init--hide-internal-commands)
        (prin1 (list (mapcar #'commandp '(guitimer-private-a guitimer-private-alias
                                         guitimer-explicit GUITIMER-private-upper guitimer-public
                                         guitimer-private-helper))
                     (funcall 'guitimer-private-a 41)
                     (funcall 'guitimer-private-alias 41)
                     (commandp private)
                     completion-ignore-case completion-regexp-list))
        (terpri))
    (dolist (name '(guitimer-private-a guitimer-private-alias guitimer-explicit
                   GUITIMER-private-upper guitimer-public guitimer-private-helper))
      (fmakunbound name))))
