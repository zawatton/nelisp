;;; tty-menu-row.el --- The menu row from startup through M-x -*- lexical-binding: t; -*-
;; Run with tools/tty-compare.py; tty-menu-row.gnu is GNU Emacs 31.1's.
;; tty-rows: [0]
;; tty-keys: ["x", "\u001bxwhat-cursor-position\r"]

(write-region "ready\n" nil (getenv "TTY_OUT") nil (quote silent))
