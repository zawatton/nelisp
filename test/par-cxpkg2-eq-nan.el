;; -*- lexical-binding: t; -*-
(let ((x (log -1.0)) (y (log -1.0)))
  (prin1 (list (eq x x) (eq x y) (= x x)))
  (terpri))
