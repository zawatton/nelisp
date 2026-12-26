;;; Written for the par-langs2 comparison: the GNU tree ships no Common
;;; Lisp sample.

(defpackage :shapes
  (:use :cl)
  (:export #:area #:circle))

(in-package :shapes)

(defvar *count* 0
  "Number of shapes made.")

(defconstant +pi+ 3.14159d0)

(defclass circle ()
  ((radius :initarg :radius
           :accessor radius
           :type real)))

(defgeneric area (shape)
  (:documentation "Return the area of SHAPE."))

(defmethod area ((c circle))
  (* +pi+ (expt (radius c) 2)))

#| A block comment
   on two lines. |#

(defmacro with-circle ((name r) &body body)
  `(let ((,name (make-instance 'circle :radius ,r)))
     (incf *count*)
     ,@body))

(defun total-area (radii &key (scale 1))
  "Sum the areas of circles of RADII."
  (loop for r in radii
        for i from 0
        when (plusp r)
          sum (with-circle (c (* r scale))
                (area c))
        else do (warn "bad radius ~a at ~d" r i)))

(defstruct (point (:conc-name pt-))
  x
  y)

(handler-case (total-area '(1 2 3))
  (error (e)
    (format t "~&failed: ~a~%" e)))
