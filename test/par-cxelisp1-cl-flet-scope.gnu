direct global
function 4
nested 5
shadow 3
list (2 3 4)
expansion (let* ((--cl-f-- (cl-function (lambda (x) (cl-block f (+ x 1)))))) (progn (funcall --cl-f-- 2)))
nil-body nil
empty 3
wrong (error wrong-number-of-arguments (#[(x) ((cl-block f x)) nil] 0))
global-after global
