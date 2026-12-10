;;; par-language-environment-japanese.el --- State after the first switch -*- lexical-binding: t; -*-

;; Batch GNU Emacs initializes keyboard coding from the process locale.
;; Use the same live terminal and keyboard settings under C and C.UTF-8.
(set-keyboard-coding-system 'iso-latin-2-unix)
(set-terminal-coding-system 'iso-latin-1-unix)
(set-language-environment "Japanese")
(dolist (row (list (list 'current-language-environment current-language-environment)
                  (list 'default-process-coding-system default-process-coding-system)
                  (list 'coding-system-priority-list (coding-system-priority-list))
                  (list 'keyboard-coding-system (keyboard-coding-system))
                  (list 'terminal-coding-system (terminal-coding-system))
                  (list 'default-input-method default-input-method)
                  (list 'char-width (char-width ?あ))
                  (list 'buffer-file-coding-system
                        (default-value 'buffer-file-coding-system))))
  (prin1 row)
  (terpri))
