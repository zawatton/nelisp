;;; tty-menu-keys.el --- One menu-bar entry per key -*- lexical-binding: t; -*-
;; Run with tools/tty-compare.py; tty-menu-keys.gnu is GNU Emacs 31.1's.
;; Isearch and the minibuffer inherit maps that bind the same menu key, and
;; Org hides Outline's menus by binding their keys to `undefined'.
;; tty-rows: [0]
;; tty-keys: ["\u0013", "\u0007", "\u0018b", "\u0007", "\u0018\u0006note.org\r"]

(setq default-directory (file-name-as-directory (getenv "HOME")))
(write-region "ready\n" nil (getenv "TTY_OUT") nil (quote silent))
