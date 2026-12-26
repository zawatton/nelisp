;;; par-cxelisp2-marker-print-bounds.el --- marker printer boundaries -*- lexical-binding: t; -*-
(dolist (printer '(prin1 princ print))
  (with-temp-buffer
    (insert "xy")
    (let ((marker (copy-marker 1)))
      (narrow-to-region 2 3)
      (prin1 (list printer
                   (condition-case err
                       (funcall printer '(a b) marker)
                     (error (cadr err)))
                   (point) (marker-position marker)))
      (terpri))))
