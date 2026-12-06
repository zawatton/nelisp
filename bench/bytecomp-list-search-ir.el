;;; bytecomp-list-search-ir.el --- Instruction counts for identity searches -*- lexical-binding: t; -*-

;; Load this driver after nemacs-runtime-dump-reinit. Run each row at two
;; iteration counts with Callgrind and subtract the slope of its control row.
;; A baseline that fails to return from a circular miss has no finite slope.

(defun bc-list-search-ir-run (operation row count &optional control)
  "Run OPERATION on ROW COUNT times, or run its loop control."
  (let* ((search (if control #'ignore (symbol-function operation)))
         (hit (make-symbol "hit"))
         (miss (make-symbol "missing"))
         (needle (if (memq row '(hit dotted-hit circular-hit)) hit miss))
         (alist (eq operation 'assq))
         (element (if alist (cons hit 42) hit))
         (filler (if alist (cons 'other 0) 'other))
         (tail (list element))
         (input (append (make-list 32 filler) tail))
         (expected-error (cond ((eq row 'dotted-miss) 'wrong-type-argument)
                               ((eq row 'circular-miss) 'circular-list)))
         (gc-cons-threshold most-positive-fixnum)
         (gc-cons-percentage 1.0)
         result)
    (cond ((memq row '(dotted-hit dotted-miss)) (setcdr tail 'end))
          ((memq row '(circular-hit circular-miss)) (setcdr tail input)))
    (dotimes (_ count)
      (setq result
            (condition-case err
                (funcall search needle input)
              (wrong-type-argument (car err))
              (circular-list (car err)))))
    (unless (or control (zerop count)
                (eq result
                    (or expected-error
                        (and (eq needle hit)
                             (if alist element tail)))))
      (error "Unexpected %S result on %S" operation row))
    (princ "IR-DONE\n")))
