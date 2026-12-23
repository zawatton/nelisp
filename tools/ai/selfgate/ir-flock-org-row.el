;;; ir-flock-org-row.el --- Org cycle instruction window  -*- lexical-binding: t; -*-

(defun selfgate-flock-org-operation-window (step)
  "Wrap STEP in the instruction window, leaving fixture checks outside it."
  (lambda ()
    (pcf-ir-request 0)
    (unwind-protect (funcall step)
      (pcf-ir-request 1))))

(advice-add 'selfgate-flock-step :filter-return #'selfgate-flock-org-operation-window)
