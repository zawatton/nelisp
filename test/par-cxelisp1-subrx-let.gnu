if-ok 7
if-fail no
if-symbol 5
if-test 4
if-legacy (error error ("`let' bindings can have only one value-form" > 2 1))
if-empty yes
if-empty-else nil
when-ok 7
when-fail nil
and-empty-body 4
and-empty-list t
and-test 10
macro-if (let* ((x (and t 3))) (if x x nil))
macro-and (let* ((x (and t 3))) (and x x))
