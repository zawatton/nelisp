;;; par-vendor-bytecode-tier.el --- CL and EIEIO bake semantics -*- lexical-binding: t; -*-
(require 'cl-seq)
(require 'eieio)

(defun par-vendor-bytecode-row (label result)
  (princ (format "%s %S\n" label result)))

(let ((items '((a . 1) (b . 2) (c . 1) (d . 3) (e . 2))))
  (par-vendor-bytecode-row
   "keep-last" (cl-remove-duplicates items :test #'= :key #'cdr))
  (par-vendor-bytecode-row
   "keep-first" (cl-remove-duplicates items :test #'= :key #'cdr :from-end t))
  (par-vendor-bytecode-row
   "bounds" (cl-remove-duplicates items :test #'= :key #'cdr :start 1 :end 5))
  (par-vendor-bytecode-row
   "test-not" (cl-remove-duplicates items :test-not #'/= :key #'cdr))
  (par-vendor-bytecode-row
   "remove-if" (cl-remove-if #'cl-evenp items :key #'cdr :start 1 :end 4))
  (par-vendor-bytecode-row
   "different-test" (cl-remove-duplicates (list (copy-sequence "a") "a")
                                         :test #'eq)))

(defclass par-vendor-bytecode-parent ()
  ((number :initarg :number :initform 5)
   (missing)))
(defclass par-vendor-bytecode-child (par-vendor-bytecode-parent)
  ((tag :initform 'child)))

(let ((default (make-instance 'par-vendor-bytecode-child))
      (given (make-instance 'par-vendor-bytecode-child :number 9)))
  (par-vendor-bytecode-row
   "initializers" (list (oref default number) (oref default tag) (oref given number)))
  (par-vendor-bytecode-row
   "inheritance" (object-of-class-p given 'par-vendor-bytecode-parent))
  (par-vendor-bytecode-row
   "slot-unbound" (condition-case err (oref default missing) (error (car err))))
  (cl-defmethod par-vendor-bytecode-method ((_ par-vendor-bytecode-parent)) 'old)
  (par-vendor-bytecode-row "before-redefinition" (par-vendor-bytecode-method given))
  (cl-defmethod par-vendor-bytecode-method ((_ par-vendor-bytecode-parent)) 'new)
  (par-vendor-bytecode-row "after-redefinition" (par-vendor-bytecode-method given))
  (let ((calls 0)
        (call-type-of (symbol-function 'type-of)))
    (let ((advice (lambda (original object)
                    (setq calls (1+ calls))
                    (funcall original object))))
      (unwind-protect
          (progn
            (advice-add 'type-of :around advice)
            (par-vendor-bytecode-row
             "advised-type" (list (funcall 'type-of given) (> calls 0))))
        (advice-remove 'type-of advice))
      (par-vendor-bytecode-row
       "restored-type" (eq (symbol-function 'type-of) call-type-of)))))
