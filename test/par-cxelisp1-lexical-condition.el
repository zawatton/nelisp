;;; par-cxelisp1-lexical-condition.el --- uninterned lexical handler -*- lexical-binding: t; -*-
(let ((var (make-symbol "cxelisp-uninterned-lexical")))
  (prin1 (eval
          (list 'condition-case var
                (list 'signal (list 'quote 'error) (list 'quote '(payload)))
                (list 'error var))
          t))
  (terpri))
