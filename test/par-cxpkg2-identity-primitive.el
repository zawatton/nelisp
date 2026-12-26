;; -*- lexical-binding: t; -*-
(prin1 (list (primitive-function-p (symbol-function 'identity))
             (closurep (symbol-function 'identity))) )
(terpri)
