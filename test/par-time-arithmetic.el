;;; par-time-arithmetic.el --- GNU time arithmetic -*- lexical-binding: t; -*-

(defun par-time-print (value)
  (prin1 value)
  (terpri))

(dolist (time '(42 -42 0.5 -0.1 (0 7) (0 7 . 123)
                (1 2 -1 -2) (-1 65535 999999 999999)
                (8192 0 0 59604) (8192 0 0 59605) (26800 40000 123456 789)
                (0 0 1 2000001 ignored) (0 0 1 . ignored)
                (13 . 7) (-13 . 7)
                (4503599627370496 . 9007199254740993)
                (-1000000000000000000000000 . 100000000000000000000003)
                (1000000000000000 0 0 1)))
  (par-time-print
   (list (time-convert time t) (time-convert time 'integer)
         (time-convert time 'list) (time-convert time 100000000000000000003)
         (float-time time))))

(dolist (current-time-list '(t nil))
  (dolist (operands '(((26800 40000 123456 789) 0.5)
                      ((26800 40000 123456 789) 0.1)
                      ((1730000000123456789 . 1000000000) 0.5)
                      ((1 . 4294967311) (3 . 4294967317))
                      ((-99999999999999999999 . 100000000000000000003) 2)
                      (5 2) ((0 0 0 1) (0 0 0 2))))
    (let ((a (car operands)) (b (cadr operands)))
      (par-time-print (list (time-add a b) (time-subtract a b)
                            (time-less-p a b) (time-equal-p a b)))))
  (par-time-print (list (time-subtract nil nil) (time-less-p nil nil)
                        (time-equal-p nil nil) (time-equal-p nil 0)
                        (integerp (time-convert nil 'integer))
                        (time-less-p 0 nil) (time-less-p nil 0)
                        (if current-time-list
                            (= (length (current-time)) 4)
                          (= (cdr (current-time)) 1000000000)))))

;; Invalid values and output frequencies must follow the same error paths.
(dolist (args '((1.0e+INF t) (0.0e+NaN t) ((1 . 0) t) ((1 . -3) t) ((1 . 2.0) t) ((1) t)
                ((0 0 nil 0) t) ((0 0 100000000000000000000) t)
                ((0 1 x) t) (1 0) (1 -2) (1 invalid)))
  (par-time-print
   (condition-case err (apply #'time-convert args) (error err))))
