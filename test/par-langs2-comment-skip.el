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
;; Ends of lines and of block comments after quotes, `*' and `/'.
(pl2-skip 'c++-mode "a = *p / 2; // it's\n\"x'\" + 'y\"' /* b */\nc(\"//\", '*'); d\n\" // e\n f * g; // \"h\n")

;; A `syntax-table' property, or a category that carries one, counts only
;; while it is there.
(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (insert "a <b> c")
  (setq parse-sexp-lookup-properties t)
  (let ((depth (lambda (label)
                 (pl2-say "%s %d" label (nth 0 (parse-partial-sexp 1 4))))))
    (funcall depth "plain")
    (put-text-property 3 4 'syntax-table '(4 . ?>))
    (funcall depth "property")
    (remove-text-properties 3 4 '(syntax-table nil))
    (funcall depth "removed")
    (put 'pl2-cat 'syntax-table '(4 . ?>))
    (put-text-property 3 4 'category 'pl2-cat)
    (funcall depth "category")
    (put 'pl2-cat 'syntax-table nil)
    (funcall depth "category cleared")
    (put 'pl2-cat 'syntax-table '(4 . ?>))
    (funcall depth "category set")
    (set-text-properties 3 4 nil)
    (funcall depth "replaced")))

;; A parse that starts, ends and resumes inside and between several runs.
(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (insert "a <b <c> d> (e <f>) g")
  (setq parse-sexp-lookup-properties t)
  (dolist (pos '(3 6 16))
    (put-text-property pos (1+ pos) 'syntax-table '(4 . ?>)))
  (dolist (pos '(8 11 18))
    (put-text-property pos (1+ pos) 'syntax-table '(5 . ?<)))
  (dolist (from '(1 3 4 7 12))
    (let ((out nil))
      (dotimes (k (- (1+ (point-max)) from))
        (let ((s (parse-partial-sexp from (+ from k))))
          (push (format "%d/%S" (nth 0 s) (nth 1 s)) out)))
      (pl2-say "%d %s" from (mapconcat #'identity (nreverse out) " ")))))
