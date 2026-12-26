;;; -*- lexical-binding: t -*-
(dolist (f (list #'floor #'ceiling #'round #'truncate))
  (dolist (a '((54043195528445955 3) (54043195528445955 3.0) (-54043195528445955 3.0) (7 2.0) (-7 2.0) (7.5 2) (1.0e20 3) (5 1.0e+INF) (-5 -1.0e+INF) (7 0.3) (18014398509481985 0.5)))
    (princ (format "%S %S\n" a (condition-case e (apply f a) (error e))))))
