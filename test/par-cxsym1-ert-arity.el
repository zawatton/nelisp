;;; par-cxsym1-ert-arity.el --- ERT macro arity parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(prin1 (func-arity 'ert-deftest))
(terpri)
