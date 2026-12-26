;;; par-length-char-table.el --- length of a char-table from compiled code -*- lexical-binding: t -*-

;;; Code:

(defun par-length-of (object) (length object))
(byte-compile 'par-length-of)
(dolist (object (list (make-char-table nil) (make-char-table 'par-length)
                      (make-vector 8 nil) (make-vector 7 nil) [1 2 3]))
  (prin1 (list (length object) (par-length-of object)
               (funcall (symbol-function 'length) object)))
  (terpri))

;;; par-length-char-table.el ends here
