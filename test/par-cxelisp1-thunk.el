;;; par-cxelisp1-thunk.el --- thunk API parity probes -*- lexical-binding: t; -*-
(require 'thunk)

(let* ((n 0)
      (d (thunk-delay (setq n (1+ n)) n)))
  (prin1 (list 'before (thunk-evaluated-p d)))
  (terpri)
  (prin1 (list 'first (thunk-force d)))
  (terpri)
  (prin1 (list 'second (thunk-force d) n))
  (terpri)
  (prin1 (list 'after (thunk-evaluated-p d)))
  (terpri))

(let* ((n 0))
  (thunk-let ((x (setq n (1+ n))))
    (prin1 (list 'lazy n))
    (terpri)
    (prin1 (list 'use-x x 'n n))
    (terpri)
    (prin1 (list 'repeat-x x 'n n))
    (terpri)))

(thunk-let* ((a 2) (b (+ a 3)))
  (prin1 (list 'let-star a b)))
(terpri)

(prin1 (list 'empty (thunk-let () 9)))
(terpri)

(condition-case err
    (thunk-force nil)
  (error (prin1 (list 'bad-force (car err) (cadr err)))))
(terpri)
