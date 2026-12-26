(setq emacs-cc-character-1--raw-char-from-name (symbol-function 'char-from-name)
      emacs-cc-character-1--raw-char-to-name (symbol-function 'char-to-name))
(fset 'char-from-name
      (apply-partially #'emacs-cc-character-1--checked-arity
                       'char-from-name 1 2
                       emacs-cc-character-1--raw-char-from-name))
(fset 'char-to-name
      (apply-partially #'emacs-cc-character-1--checked-arity
                       'char-to-name 1 1
                       emacs-cc-character-1--raw-char-to-name))
