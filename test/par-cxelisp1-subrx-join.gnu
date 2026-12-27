empty ""
one "a"
multi "abc"
sep "a,b,c"
empty-sep "ab"
unicode "λ·雪"
unibyte "a,b"
non-string (error wrong-type-argument (sequencep 2))
wrong-separator "a"
empty-p t
not-empty nil
empty-unibyte t
empty-nil nil
