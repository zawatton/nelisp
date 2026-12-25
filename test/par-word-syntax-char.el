;;; par-word-syntax-char.el --- Character syntax parity -*- lexical-binding: t; -*-

(with-temp-buffer
  (prin1 (list 'standard (mapcar #'char-syntax '(?a ?_ ?漢 ?あ ?\\ ?\s))))
  (terpri)
  (let* ((parent (copy-syntax-table))
         (child (make-syntax-table parent)))
    (modify-syntax-entry ?a "." parent)
    (set-syntax-table child)
    (insert "aa")
    (put-text-property 1 2 'syntax-table (string-to-syntax "w"))
    (prin1 (list 'inherited (char-syntax ?a)))
    (terpri)
    (modify-syntax-entry ?a "_" child)
    (modify-syntax-entry ?漢 "." child)
    (prin1 (list 'overrides (char-syntax ?a) (char-syntax ?漢)
                 (with-temp-buffer (char-syntax ?a)) (char-syntax ?a)))
    (terpri))
  (prin1 (list 'invalid
               (mapcar (lambda (x)
                         (condition-case err (char-syntax x) (error (car err))))
                       '(-1 4194304 a))))
  (terpri))
