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

;; Reading rejected non-command aliases must not intern their public names.
(when (fboundp 'emacs-init--read-vendor-command-forms)
  (with-temp-buffer
    (insert "(defalias 'par-command-alias-probe 'par-command-target-probe)\n"
            "(define-obsolete-function-alias 'par-noncommand-alias-probe 'identity \"1\")\n"
            "(autoload 'par-command-target-probe \"unused\" nil t)\n")
    (let (aliases)
      (emacs-init--read-vendor-command-forms
       (lambda (form)
         (if (eq (car form) 'defalias) (push form aliases)
           (emacs-init--install-vendor-function-form form))))
      (dolist (form (nreverse aliases))
        (emacs-init--install-vendor-function-form form))))
  (unless (and (commandp (intern-soft "par-command-alias-probe"))
               (not (intern-soft "par-noncommand-alias-probe")))
    (error "Command alias scan interned a rejected declaration or lost a public alias")))
