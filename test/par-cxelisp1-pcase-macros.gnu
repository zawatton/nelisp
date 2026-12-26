(pcase-expansion (if (numberp value . <gensym>) (let ((x value . <gensym>) . <gensym>) x . <gensym>) (quote <gensym> . <gensym>) . <gensym>))
(pcase-let-expansion (progn (ignore (consp value . <gensym>) . <gensym>) (let* ((<gensym> (car-safe value . <gensym>) . <gensym>) (<gensym> (cdr-safe value . <gensym>) . <gensym>) . <gensym>) (progn (ignore (consp <gensym> . <gensym>) . <gensym>) (let* ((<gensym> (car-safe <gensym> . <gensym>) . <gensym>) (<gensym> (cdr-safe <gensym> . <gensym>) . <gensym>) . <gensym>) (progn (ignore (null <gensym> . <gensym>) . <gensym>) (let ((a <gensym> . <gensym>) (b <gensym> . <gensym>) . <gensym>) (+ a b . <gensym>) . <gensym>) . <gensym>) . <gensym>) . <gensym>) . <gensym>) . <gensym>))
literal one
wildcard any
nil (error error ("Unknown pattern ‘nil’"))
list yes
cons (a b)
vector (error error ("Unknown pattern ‘[(pred numberp) x]’"))
or small
not (error error ("Unknown not pattern: (not 1)"))
guard 3
pred string
app starts-a
backquote (a 2)
nested-list (error wrong-type-argument (symbolp (a b)))
empty-list empty
pcase-let-list 3
pcase-let-vector 7
pcase-let-rest (1 2 3)
pcase-let-nil (error setting-constant (nil))
pcase-let-mismatch 1
pcase-dolist (3 7)
(compiled-parity 5 5 nil nil)
