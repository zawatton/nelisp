;;; synscen4-delete-guards.el --- supplementary decline guard counters -*- lexical-binding: t; -*-
;; Load after synscen4.el, then call syn4-run with SYN4_PROBE=1.
(fset 'syn4-original-probes (symbol-function 'syn4-probes))
(defun syn4-probes ()
  (syn4-original-probes)
  (fset 'syn4-counted-reference-delete (symbol-function 'nelisp--delete-region-reference))
  (fset 'nelisp--delete-region-reference
        (lambda (start end)
          (when syn4-active
            (let ((b (current-buffer)))
              (when (nelisp-buffer-overlays b) (syn4-add 'delete-overlay-guard 1))
              (when (nelisp-buffer-text-properties b) (syn4-add 'delete-property-guard 1))))
          (syn4-counted-reference-delete start end))))
