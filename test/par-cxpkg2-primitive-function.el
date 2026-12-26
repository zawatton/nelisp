;;; par-cxpkg2-primitive-function.el --- primitive function metadata -*- lexical-binding: t; -*-
(prin1 (list (closurep (symbol-function (quote identity))) (primitive-function-p (symbol-function (quote identity))) (subr-primitive-p (symbol-function (quote identity)))))
(terpri)
