;;; par-cxsym1-buffer-string.el --- buffer-string arity and properties -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name))
      nil t)
(with-temp-buffer
  (insert "ab")
  (put-text-property 1 2 'cxsym1-test 'kept)
  (let ((result (buffer-string)))
    (prin1 (list (func-arity 'buffer-string)
                 result
                 (get-text-property 0 'cxsym1-test result)))
    (terpri)))
