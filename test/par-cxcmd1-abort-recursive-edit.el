;; -*- lexical-binding: t; -*-
(condition-case err
    (call-interactively 'abort-recursive-edit)
  (error (princ (format "%S
" err))))
