(setq emacs-line-builtins--raw-narrow-to-page (symbol-function 'narrow-to-page)
      emacs-line-builtins--raw-forward-page (symbol-function 'forward-page)
      emacs-line-builtins--raw-backward-page (symbol-function 'backward-page))
(fset 'narrow-to-page
      (apply-partially #'emacs-line-builtins--checked-page-arity
                       emacs-line-builtins--raw-narrow-to-page))
(fset 'forward-page
      (apply-partially #'emacs-line-builtins--checked-page-arity
                       emacs-line-builtins--raw-forward-page))
(fset 'backward-page
      (apply-partially #'emacs-line-builtins--checked-page-arity
                       emacs-line-builtins--raw-backward-page))
