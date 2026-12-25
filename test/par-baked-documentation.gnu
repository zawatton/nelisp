(seq-filter "Return a list of all the elements in SEQUENCE for which PRED returns non-nil.
This does not modify SEQUENCE.

(fn PRED SEQUENCE)")
(when "If COND yields non-nil, do BODY, else return nil.
When COND yields non-nil, eval BODY forms sequentially and return
value of last one, or nil if there are none.

(fn COND &rest BODY)")
(gv-deref "Dereference REF, returning the referenced value.
This is like the `*' operator of the C language.
REF must have been previously obtained with `gv-ref'.

(fn REF)")
(string-match-p "Same as `string-match' except this function does not change the match data.

(fn REGEXP STRING &optional START)")
(font-lock-default-function "

(fn MODE)")
(external-doc "External documentation, λ.")
