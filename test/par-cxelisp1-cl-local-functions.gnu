flet-call 10
flet-exp (let* ((--cl-f-- (cl-function (lambda (x) (cl-block f (+ x 1)))))) (progn (funcall --cl-f-- 2)))
flet-func-exp 7
flet-shadow 3
labels-rec 120
labels-mutual t
labels-exp (let* ((--cl-f-- #'(lambda (x) (progn x)))) (funcall --cl-f-- 1))
labels-return 7
empty 3
compiled 6
labels-compiled 6
wrong (error wrong-number-of-arguments (#[(x) ((cl-block f x)) nil] 0))
