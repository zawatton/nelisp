;;; ir-rqtr-row.el --- First require of Transient -*- lexical-binding: t; -*-

(defun selfgate-rqtr (n)
  "Require Transient once in a fresh process."
  (unless (and (<= 0 n 1) (not (featurep 'transient)))
    (error "rqtr requires a fresh process without Transient"))
  (when (= n 1)
    (unless (and (eq (require 'transient) 'transient)
                 (featurep 'transient) (fboundp 'transient-setup))
      (error "Transient did not finish loading")))
  (princ "RQTR-COMPLETE\n"))
