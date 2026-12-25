;;; par-syntax-macro-indentation.el --- Bootstrap macro indentation -*- lexical-binding: t; -*-

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(defvar-local status nil\n\"Current status.\")\n"
          "(letrec ((walk (lambda () (walk))))\n(walk))\n"
          "(with-demoted-errors \"Error: %S\"\n(work))\n")
  (indent-region (point-min) (point-max))
  (prin1 (cons 'indented (split-string (buffer-string) "\n" t)))
  (terpri))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "\\'x 'y")
  (prin1 (cons 'prefix-positions
               (mapcar (lambda (pos)
                         (goto-char pos)
                         (backward-prefix-chars)
                         (point))
                       '(3 6))))
  (terpri))
