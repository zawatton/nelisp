;;; par-langs2-comment-skip.el --- forward-comment in several syntaxes -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

;; Every position of a text, forward and backward by 1, 2 and many comments:
;; the runtime's comment scanner against GNU syntax.c.
(defun pl2-skip (mode text)
  (with-temp-buffer
    (let ((inhibit-message t)) (funcall mode))
    (insert text)
    (syntax-propertize (point-max))
    (pl2-say "== %S %S" mode text)
    (dolist (count '(1 2 100 -1 -2 -100))
      (let ((out nil) (pos (point-min)))
        (while (<= pos (point-max))
          (goto-char pos)
          (let ((r (forward-comment count)))
            (push (if r (format "%d" (point)) (format "!%d" (point))) out))
          (setq pos (1+ pos)))
        (pl2-say "%d %s" count (mapconcat #'identity (nreverse out) " "))))))

(pl2-skip 'emacs-lisp-mode "a ; one\n;; two\n  (x) ; three\n\"; no\" ;")
(pl2-skip 'lisp-mode "#| a #| nested |# b |# x ; c\n#|open")
(pl2-skip 'c-mode "int x; /* a */ /* b\n c */ // d\n  // e\ny = \"/* no */\"; z /* open")
(pl2-skip 'c++-mode "a /*/ b */ c */ \\\n // d \\\n e\n f")
(pl2-skip 'java-mode "/** doc */\nclass A { // x\n }\n/**/ */")
(pl2-skip 'python-mode "x = 1  # a\n\n# b\ny = '#' # c")
(pl2-skip 'sql-mode "select -- a\n/* b */ 1 - -2 -- c\n")
(pl2-skip 'sh-mode "a=$# # c\necho \"#\" ${x#y} # d\n")
(pl2-skip 'perl-mode "$#a; # c\n s#x#y#; # d\n")
(pl2-skip 'css-mode "a { } /* b */ // c\n d /* e */")
(pl2-skip 'pascal-mode "x { a } (* b *) y {open")
