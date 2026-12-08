;;; par-mapatoms-initial.el --- Initial obarray through a legacy vector -*- lexical-binding: t; -*-

;; Check the interned object's identity across a collection in the callback.
(prin1
 (condition-case err
     (funcall (byte-compile
               (lambda (target)
                 (let ((visits 0))
                   (list 'legacy-initial
                         (mapatoms (lambda (symbol)
                                     (when (eq symbol target)
                                       (garbage-collect)
                                       (setq visits (1+ visits))))
                                   (vector obarray))
                         visits))))
              (intern "par-mapatoms-legacy-initial"))
   (error (list 'legacy-initial err))))
(terpri)
