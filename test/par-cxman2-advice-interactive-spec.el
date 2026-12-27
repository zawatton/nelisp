;;; par-cxman2-advice-interactive-spec.el --- advice interactive specs -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'advice-spec-normal (advice-eval-interactive-spec '(list 1 2)))) (terpri)
(prin1 (list 'advice-spec-edge (advice-eval-interactive-spec nil))) (terpri)
(prin1 (list 'advice-spec-wrong (cxman2-capture (lambda () (advice-eval-interactive-spec '(car 17)))))) (terpri)
