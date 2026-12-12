;;; par-uncomment-syntax.el --- Syntax after edits in a narrowed comment -*- lexical-binding: t; -*-

(require 'newcomment)
(require 'python)

(dolist (mode '(emacs-lisp-mode python-mode))
  (with-temp-buffer
    (funcall mode)
    (insert (if (eq mode 'python-mode)
                "# x = 42\n# y = 20\n"
              ";; (setq x 42)\n;; (setq y 20)\n"))
    (goto-char 5)
    (set-mark 8)
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (uncomment-region (point-min) (point-max))
    (print (list mode (split-string (buffer-string) "\n") (point) (mark)
                 buffer-undo-list syntax-propertize--done before-change-functions))))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "abcX")
  (setq-local syntax-propertize-function
              (lambda (start end)
                (put-text-property start end 'syntax-table (string-to-syntax " "))))
  (print (list 'backward (skip-syntax-backward " ") (point) syntax-propertize--done)))

;; The deleted prefix may reveal syntax that requires the full propertizer.
(dolist (mode '(emacs-lisp-mode python-mode))
  (with-temp-buffer
    (funcall mode)
    (insert (if (eq mode 'python-mode)
                "# x = 1\n# s = \"\"\"text\"\"\"\n"
              ";; (foo)\n;; (list ##)\n"))
    (uncomment-region (point-min) (point-max))
    (print (list 'revealed mode (split-string (buffer-substring-no-properties
                                               (point-min) (point-max)) "\n")
                 (get-text-property 13 'syntax-table)
                 syntax-propertize--done))))
