;;; par-cxman1-delq.el --- delq mutation and argument rows -*- lexical-binding: t; -*-

(let ((items (list 'a 'b 'c)))
  (delq 'b items)
  (prin1 items))
(terpri)
(prin1 (delq 'missing nil)) (terpri)
(prin1 (condition-case e (delq 'a 7) (error (cons (car e) (cdr e))))) (terpri)
