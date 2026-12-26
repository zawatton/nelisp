;;; -*- lexical-binding: t; -*-
(let ((n 0))
  (prin1 (list (condition-case e
                   (let ((inhibit-quit nil))
                     (sort (list 5 4 3 2 1)
                           (lambda (a b) (setq n (1+ n))
                             (when (= n 2) (setq quit-flag t)) (< a b))))
                 (quit (list (quote quit) e)))
               n))
  (terpri))
