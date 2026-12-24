;;; compile-as-terminal-build.el --- free-variable check without a window system -*- lexical-binding: t; -*-

;; Loaded by `make compile'.  CI compiles with an Emacs built without a window
;; system, where the variables of scroll-bar.el, tool-bar.el, image.el and the
;; X code do not exist.  A GTK build knows them, so a missing (defvar NAME)
;; passed locally and failed only on CI (2026-12-25).  This makes the byte
;; compiler's free-variable check treat them as unknown on every build.

;;; Code:

(require 'bytecomp)
(defvar nelisp-compile-terminal--checking nil)
(dolist (e load-history)
  (when (and (car e) (string-match-p "/\\(scroll-bar\\|tool-bar\\|fringe\\|dnd\\|x-dnd\\|fontset\\|image\\|mwheel\\|common-win\\|x-win\\|pgtk-win\\|pgtk-dnd\\|touch-screen\\)\\.el" (car e)))
    (dolist (d (cdr e)) (when (and d (symbolp d)) (put d 'nelisp-window-system-only t)))))
(mapatoms (lambda (s) (when (and (boundp s) (string-match-p "\\`\\(x\\|pgtk\\|xft\\|gdk\\)-" (symbol-name s)) (special-variable-p s)) (put s 'nelisp-window-system-only t))))
(advice-add 'boundp :around (lambda (f s) (and (not (and nelisp-compile-terminal--checking (symbolp s) (get s 'nelisp-window-system-only))) (funcall f s))))
(advice-add 'byte-compile-free-vars-warn :around (lambda (f &rest a) (let ((nelisp-compile-terminal--checking t)) (apply f a))))

;;; compile-as-terminal-build.el ends here
