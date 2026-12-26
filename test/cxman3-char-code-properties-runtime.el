(setq emacs-cc-character-1--raw-get-char-code-property (symbol-function 'get-char-code-property)
      emacs-cc-character-1--raw-put-char-code-property (symbol-function 'put-char-code-property))
(fset 'get-char-code-property
      (apply-partially #'emacs-cc-character-1--checked-arity
                       'get-char-code-property 2 2
                       emacs-cc-character-1--raw-get-char-code-property))
(fset 'put-char-code-property
      (apply-partially #'emacs-cc-character-1--checked-arity
                       'put-char-code-property 3 3
                       emacs-cc-character-1--raw-put-char-code-property))
