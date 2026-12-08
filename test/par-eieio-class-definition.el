;;; par-eieio-class-definition.el --- EIEIO class definition parity -*- lexical-binding: t; -*-

(require 'eieio)

(defclass par-eieio-parent ()
  ((count :initarg :count :initform 1)
   (shared :allocation :class :initform 'parent)))

(eval
 '(defclass par-eieio-child (par-eieio-parent)
    ((count :initform 2)
     (label :initarg :label :initform "child")
     (items :initform (list 'default))
     (when-bound)
     (shared :allocation :class :initform 'child)))
 t)

(cl-defmethod par-eieio-describe ((object par-eieio-parent))
  (list 'parent (oref object count)))

(cl-defmethod par-eieio-describe ((object par-eieio-child))
  (list 'child (cl-call-next-method) (oref object label)))

(let ((defaults (make-instance 'par-eieio-child))
      (override (make-instance 'par-eieio-child :count 7 :label "override")))
  (dolist (row
           (list
            (cons 'slots (mapcar #'cl--slot-descriptor-name
                                (eieio-class-slots 'par-eieio-child)))
            (list 'initargs (oref override count) (oref override label))
            (list 'defaults (oref defaults count) (oref defaults label)
                  (oref defaults items) (slot-boundp defaults 'when-bound)
                  (oref defaults shared)
                  (oref (make-instance 'par-eieio-parent) shared))
            (list 'dispatch (par-eieio-describe override)
                  (par-eieio-describe (make-instance 'par-eieio-parent)))
            (list 'invalid-slot
                  (condition-case err
                      (slot-value defaults 'missing)
                    (error (car err))))
            (list 'invalid-initarg
                  (condition-case err
                      (make-instance 'par-eieio-child :missing 1)
                    (error (car err))))))
    (prin1 row)
    (terpri)))
