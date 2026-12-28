;;; par-cxsym1-defaults.el --- C variable default parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(when (fboundp 'nelisp--write-stdout-bytes)
  (let ((root (expand-file-name ".." (file-name-directory load-file-name))))
    (load (expand-file-name "packages/emacs-lib-core/src/emacs-fileio-builtins.el" root)
          nil t)
    (load (expand-file-name "packages/emacs-lib-core/src/emacs-mode-builtins.el" root)
          nil t)))
(prin1 (mapcar (lambda (symbol) (list symbol (default-value symbol)))
               '(mode-name max-lisp-eval-depth buffer-file-coding-system
                 resize-mini-windows default-process-coding-system
                 inhibit-point-motion-hooks text-property-default-nonsticky)))
(terpri)
