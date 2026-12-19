;;; par-eval-first-sight.el --- One-shot and looping closures called from dynamic eval -*- lexical-binding: t; -*-

(let ((once (lambda () "default"))
      (loopy (lambda () (let ((sum 0)) (dotimes (i 5) (setq sum (+ sum i))) sum))))
  (prin1 (list (eval (list 'funcall (list 'function once)))
               (eval (list 'funcall (list 'function once)))
               (eval (list 'funcall (list 'function loopy)))
               (eval (list 'funcall (list 'function loopy)))
               (funcall loopy)))
  (terpri))
