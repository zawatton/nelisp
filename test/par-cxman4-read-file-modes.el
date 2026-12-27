;;; par-cxman4-read-file-modes.el --- interactive file mode reads -*- lexical-binding: t; -*-
(defun cxman4-read-file-modes-capture (&rest args)
  (condition-case err (apply #'read-file-modes args)
    (error (list (car err) (cdr err)))))
(prin1 (list (read-file-modes "Symbolic: ")
             (read-file-modes "Octal: ")
             (cxman4-read-file-modes-capture nil 42)))
(terpri)
