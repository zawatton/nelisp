direct (b . 2)
key (error wrong-type-argument (listp x))
string-case (error void-function (equalp))
test-not (error wrong-type-argument (number-or-marker-p a))
from-end (error error ("Bad keyword argument :from-end"))
start-end (error error ("Bad keyword argument :start"))
no-match nil
nil nil
wrong-list (error wrong-type-argument (listp 42))
dotted-entry (error wrong-type-argument (listp ((a . 1) . 2)))
