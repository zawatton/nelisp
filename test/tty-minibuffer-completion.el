;;; tty-minibuffer-completion.el --- M-x and C-x b completion -*- lexical-binding: t; -*-
;; Run with tools/tty-compare.py; tty-minibuffer-completion.gnu is GNU
;; Emacs 31.1's.  M-x completes and refuses an unknown name, *Completions*
;; shows while the minibuffer waits, lists no internal buffer and goes when
;; the minibuffer does.
;; tty-rows: [0, 21, 23]
;; tty-keys: ["\u001bx", "whit", "\t", "\u0007", "\u0018b", "\t", "\u0007", "\u001bx", "nosuchcommand\r", "\u0007"]

(write-region "ready\n" nil (getenv "TTY_OUT") nil (quote silent))
