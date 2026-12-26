;;; -*- lexical-binding: t; -*-
(require 'ansi-osc)

(defun par-cxelisp1-ansi-osc-run (function input handler-codes)
  (let ((calls nil)
        (ansi-osc--marker nil)
        (ansi-osc-handlers
         (mapcar (lambda (code)
                   (cons code (lambda (command text)
                                (push (list command text) calls))))
                 handler-codes)))
    (with-temp-buffer
      (insert input)
      (funcall function (point-min) (point-max))
      (list (buffer-string) (marker-position ansi-osc--marker)
            (nreverse calls)))))

(defconst par-cxelisp1-ansi-osc-samples
  '("plain"
    "A\e]2;title\aB"
    "A\e]2;title\e\\B"
    "A\e]2;unfinished"
    "A\e]unfinished"
    "A\e]2;\aB"
    "A\e]9;unknown\aB"
    "A\e]2;λ title\aB"
    "A\e]2;one\aB\e]2;two\e\\C"
    (unibyte-string ?A ?\e ?] ?2 ?; ?x ?\a ?B)))

(dolist (input par-cxelisp1-ansi-osc-samples)
  (condition-case error-data
      (prin1 (list 'filter input
                   (par-cxelisp1-ansi-osc-run
                    #'ansi-osc-filter-region input nil)))
    (error (prin1 (list 'filter input 'error error-data))))
  (terpri))

(dolist (input par-cxelisp1-ansi-osc-samples)
  (condition-case error-data
      (prin1 (list 'apply input
                   (par-cxelisp1-ansi-osc-run
                    #'ansi-osc-apply-on-region input '("2" ""))))
    (error (prin1 (list 'apply input 'error error-data))))
  (terpri))
