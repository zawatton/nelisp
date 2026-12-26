;;; -*- lexical-binding: t; -*-
(let ((normal (and (stringp (sentence-end)) t))
      (edge (let ((sentence-end "MARK")) (equal (sentence-end) "MARK"))))
  (prin1 (list normal edge
               (condition-case e (sentence-end 1) (error (cons 'error e)))))
  (terpri))
