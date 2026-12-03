;;; par-completion-list-dispatch.el --- Plain lists avoid obarray dispatch -*- lexical-binding: t; -*-

(let ((original (symbol-function 'obarrayp)) (calls 0)
      (names '("arch" "archive" "axis"))
      (table (make-vector 17 0))
      results)
  (intern "axis" table)
  (unwind-protect
      (progn
        (fset 'obarrayp (lambda (object)
                          (setq calls (1+ calls))
                          (funcall original object)))
        (setq results (list (try-completion "ar" names)
                            (all-completions "ar" names)
                            (try-completion "" nil)
                            (all-completions "" nil)
                            (zerop calls))))
    (fset 'obarrayp original))
  (prin1 (append results
                 (list (all-completions "a" table)
                       (try-completion "" '(lambda (s _p flag) (list s flag)))))))
(terpri)
