;;; tty-prefix-insert.el --- A prefix argument repeats a typed character -*- lexical-binding: t; -*-
;; Run with tools/tty-compare.py; tty-prefix-insert.gnu is GNU Emacs 31.1's.
;; tty-rows: [4, 5]
;; tty-keys: ["\u0015a", "\u0015\u0015b", "\u00153c", "d"]

(write-region "ready\n" nil (getenv "TTY_OUT") nil (quote silent))
