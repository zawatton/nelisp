;;; par-cxnet1-coding.el --- coding system predicate surface -*- lexical-binding: t; -*-
(dolist (value '(nil utf-8 binary raw-text-unix definitely-not-coding 7))
  (prin1 (condition-case nil
             (coding-system-p value)
           (error 'signalled)))
  (terpri))
