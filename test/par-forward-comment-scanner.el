;;; par-forward-comment-scanner.el --- Forward comment scanner parity -*- lexical-binding: t; -*-

(defun par-forward-comment-run (name text &optional count)
  (erase-buffer)
  (insert text)
  (goto-char (point-min))
  (prin1 (list name (forward-comment (or count 1)) (point)))
  (terpri))

(with-temp-buffer
  (emacs-lisp-mode)
  (par-forward-comment-run 'line "  ; comment\n tail")
  (par-forward-comment-run 'unterminated "  ; no newline"))

(with-temp-buffer
  (c++-mode)
  (par-forward-comment-run 'two-character "  /* block */ // line\n tail" 2))

(with-temp-buffer
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?{ "(}1nb" table)
    (modify-syntax-entry ?} "){4nb" table)
    (modify-syntax-entry ?- "_ 123" table)
    (modify-syntax-entry ?< "< c" table)
    (modify-syntax-entry ?> "> c" table)
    (modify-syntax-entry ?| "!" table)
    (set-syntax-table table)
    (par-forward-comment-run 'nested "{- outer {- inner -} tail -} next")
    (par-forward-comment-run 'style-c "< body > next")
    (par-forward-comment-run 'fence "| body | next")
    (erase-buffer)
    (insert "% property > tail")
    (put-text-property 1 2 'syntax-table (string-to-syntax "< c"))
    (dolist (lookup '(nil t))
      (let ((parse-sexp-lookup-properties lookup))
        (goto-char (point-min))
        (prin1 (list 'property lookup (forward-comment 1) (point)))
        (terpri)))))
