if-bind 6
if-nil no
if-multi 5
if-test 4
if-empty yes
when-bind 8
when-nil nil
when-multi 5
macro-if (let* ((x (and t 5))) (if x x nil))
macro-when (let* ((x (and t 5))) (if x x))
