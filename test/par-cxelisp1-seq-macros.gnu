(seq-let-expansion (progn (ignore (seqp (quote (1 2 . <gensym>) . <gensym>) . <gensym>) . <gensym>) (let* ((<gensym> (seq--elt-safe (quote (1 2 . <gensym>) . <gensym>) 1 . <gensym>) . <gensym>) (<gensym> (seq--elt-safe (quote (1 2 . <gensym>) . <gensym>) 0 . <gensym>) . <gensym>) . <gensym>) (let ((b <gensym> . <gensym>) (a <gensym> . <gensym>) . <gensym>) (+ a b . <gensym>) . <gensym>) . <gensym>) . <gensym>))
(seq-setq-expansion (progn (ignore (seqp (quote (1 2 . <gensym>) . <gensym>) . <gensym>) . <gensym>) (let* ((<gensym> (seq--elt-safe (quote (1 2 . <gensym>) . <gensym>) 1 . <gensym>) . <gensym>) (<gensym> (seq--elt-safe (quote (1 2 . <gensym>) . <gensym>) 0 . <gensym>) . <gensym>) . <gensym>) (progn (setq b <gensym> . <gensym>) (setq a <gensym> . <gensym>) . <gensym>) . <gensym>) . <gensym>))
let-list 3
let-vector 3
let-rest (1 2 3)
let-one 7
let-string (97 98)
let-multibyte (955 120)
let-unibyte (97 98)
let-nested (3 3)
let-value-once (9 1)
let-error (1 nil)
setq-list (1 1 2)
setq-vector (1 1 2)
setq-rest (1 1 (2 3))
setq-one (7 7)
setq-string (97 97 98)
setq-multibyte (955 955 120)
setq-unibyte (97 97 98)
setq-nested (1 1 2 3)
setq-value-once (error void-variable (n))
setq-error 1
(compiled-parity (8 9) (8 9) (8 9) (8 9))
