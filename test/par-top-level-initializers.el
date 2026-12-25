;;; par-top-level-initializers.el --- Category, EIEIO and rx initializers -*- lexical-binding: t; -*-

(require 'eieio)
(require 'rx)

(defclass par-top-level-initializers-base ()
  ((slot :initarg :slot :initform 2)))
(defclass par-top-level-initializers-child (par-top-level-initializers-base)
  ((other :initform 3)))
(cl-defgeneric par-top-level-initializers-probe (object))
(cl-defmethod par-top-level-initializers-probe ((object par-top-level-initializers-base))
  (slot-value object 'slot))
(cl-defmethod par-top-level-initializers-probe ((object par-top-level-initializers-child))
  (+ (cl-call-next-method) (slot-value object 'other)))
(prin1 (list (par-top-level-initializers-probe (par-top-level-initializers-base :slot 7))
             (par-top-level-initializers-probe (par-top-level-initializers-child))))
(terpri)

(let ((regexp (rx-to-string
               '(seq symbol-start (group (or "def" "class")) symbol-end
                     (+ space) (group (+ (any word ?_)))))))
  (prin1 (list regexp (string-match regexp "def Thing_3")
               (match-string 1 "def Thing_3") (match-string 2 "def Thing_3")
               (string-match regexp "default Thing_3")))
  (terpri))
(prin1 (regexp-opt '("class" "def" "definition" "def>" "a+b") 'words))
(terpri)

(let ((table (make-category-table))
      (chars '(?a ?b #x3042 #x3043 #x3044)))
  (define-category ?Z "Probe category" table)
  (modify-category-entry ?a ?Z table)
  (modify-category-entry '(#x3042 . #x3044) ?Z table)
  (modify-category-entry #x3043 ?Z table t)
  (prin1 (mapcar (lambda (char) (aref (aref table char) ?Z)) chars))
  (terpri)
  (prin1 (condition-case err
             (modify-category-entry ?b 0 table)
           (wrong-type-argument (car err))
           (error (car err))))
  (terpri))
