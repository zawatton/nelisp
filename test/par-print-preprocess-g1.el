;;; par-print-preprocess.el --- the sharing table cl-print reads -*- lexical-binding: t -*-

;;; Code:

(require 'cl-print)

(let* ((shared (list 'a 'b))
       (string (propertize "s" 'tag shared))
       (gensym (make-symbol "g"))
       (object (list shared (vector shared string) string gensym gensym 1 1)))
  (dolist (print-circle '(t nil))
    (dolist (print-gensym '(t nil))
      (let ((print-number-table (make-hash-table :test 'eq)))
        (print--preprocess object)
        (prin1 (list (hash-table-count print-number-table)
                     (gethash shared print-number-table)
                     (gethash string print-number-table)
                     (gethash gensym print-number-table)
                     (gethash object print-number-table)))
        (terpri)))))
(dolist (object (list '(#1=(a . #1#) #1#) '(0 . #2=(0 . #2#))))
  (dolist (print-circle '(t nil))
    (princ (cl-prin1-to-string object))
    (terpri)))

;;; par-print-preprocess.el ends here
