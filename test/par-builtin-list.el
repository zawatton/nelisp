;;; par-builtin-list.el --- a list headed by `builtin' is an ordinary list  -*- lexical-binding: t; -*-
(dolist (x '((builtin constant escape) (builtin) (builtin a . b)))
  (princ (format "%S %s\n" x x)))
(print '(keyword (builtin constant function)) (current-buffer))
(princ (buffer-string))
