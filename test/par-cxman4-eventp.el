;;; par-cxman4-eventp.el --- Event predicate parity -*- lexical-binding: t; -*-

(prin1 (list (eventp ?a)
             (eventp nil)
             (eventp "a")))
(terpri)
