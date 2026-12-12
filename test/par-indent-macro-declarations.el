;;; par-indent-macro-declarations.el --- Macro indentation metadata -*- lexical-binding: t; -*-

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(defvar-local par-indent-example nil\n\"Doc string.\")\n"
          "(letrec ((walk (lambda () (funcall walk))))\n(funcall walk))\n"
          "(with-demoted-errors \"Failure: %S\"\n(message \"x\"))\n")
  (let ((inhibit-message t))
    (indent-region (point-min) (point-max)))
  (prin1 (list (get 'defvar-local 'lisp-indent-function)
               (get 'defvar-local 'doc-string-elt)
               (get 'letrec 'lisp-indent-function)
               (get 'with-demoted-errors 'lisp-indent-function)
               (split-string (buffer-string) "\n" t)))
  (terpri))
