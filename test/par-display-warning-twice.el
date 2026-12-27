;;; par-display-warning-twice.el --- a second warning is appended -*- lexical-binding: t; -*-

(prin1 (condition-case err
           (progn (display-warning 'par-a "first") (display-warning 'par-b "second") 'ok)
         (error err)))
(terpri)
(prin1 (condition-case err
           (progn (defvaralias 'par-alias-a 'par-base-a) (set 'par-base-a 1)
                  (defvar par-alias-b 2) (defvar par-base-b 3)
                  (defvaralias 'par-alias-b 'par-base-b)
                  (defvar par-alias-c 4) (defvar par-base-c 5)
                  (defvaralias 'par-alias-c 'par-base-c)
                  (list par-alias-a par-alias-b par-alias-c))
         (error err)))
(terpri)
