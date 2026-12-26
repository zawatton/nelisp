;;; par-cxpkg2-closurep-bytecode-function.el --- bytecode closure predicate -*- lexical-binding: t; -*-
(prin1 (closurep (byte-compile (lambda (x) x))))
(terpri)
