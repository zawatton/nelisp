;;; par-pps-comment-styles.el --- parse-partial-sexp over comment styles  -*- lexical-binding: t; -*-
;; Two-character comment enders take their style from their first
;; character (syntax.c SYNTAX_FLAGS_COMMENT_STYLE): "*/" ends a style-a
;; "/*" comment although `/' carries the b flag.  One line per text: the
;; state at every position.
(setq print-escape-newlines t)
(defun par-pps-run (mode texts)
  (with-temp-buffer
    (funcall mode)
    (dolist (txt texts)
      (erase-buffer) (insert txt)
      (let ((p (point-min)) out)
        (while (<= p (point-max))
          (let ((s (parse-partial-sexp (point-min) p)))
            (push (list (nth 0 s) (nth 3 s) (nth 4 s) (nth 7 s) (nth 8 s)) out))
          (setq p (1+ p)))
        (print (list mode txt (nreverse out)))))))
(par-pps-run 'c-mode '("a /* c */ x" "  /* c */ int x;\n  y;" "/**/x" "/* a\n b */ // c\nd"
                       "x // a /* b\ny */" "f(/* ) */ 1)" "\"/*\" x" "/* \" */ \"a\""))
(par-pps-run 'c++-mode '("a // b\nc /* d */ e" "/*/ x */ y"))
(par-pps-run 'emacs-lisp-mode '("(a ; b\n c)" "#| x |# y" "\"a;b\" ; c\n d"))
(with-temp-buffer
  (let ((st (make-syntax-table)))
    (modify-syntax-entry ?{ "(}1nb" st)
    (modify-syntax-entry ?} "){4nb" st)
    (modify-syntax-entry ?- "_ 123" st)
    (modify-syntax-entry ?\n ">" st)
    (set-syntax-table st)
    (dolist (txt '("a {- b {- c -} d -} e" "x -- y\nz" "{- a -} -- b\nc"))
      (erase-buffer) (insert txt)
      (let ((p (point-min)) out)
        (while (<= p (point-max))
          (let ((s (parse-partial-sexp (point-min) p)))
            (push (list (nth 0 s) (nth 4 s) (nth 7 s) (nth 8 s)) out))
          (setq p (1+ p)))
        (print (list 'nested txt (nreverse out)))))))
