;;; par-char-table-p-kernel.el --- char-table-p representation checks -*- lexical-binding: t; -*-

(let ((predicate (symbol-function 'char-table-p)))
  (prin1 (cons (subrp predicate)
               (mapcar predicate
                (list nil [1 2 3] "é" (unibyte-string 233) '(nil)
                      (make-bool-vector #x400000 nil)
                      (record 'test 1 2)
                      (syntax-table)
                      (make-char-table 'test)))))
  (terpri))
