;;; standalone-eln-limple-handler-fixture.el --- Native exits fixture -*- lexical-binding: t; -*-

(defun nelisp-test-eln-condition (callback value)
  (condition-case condition
      (funcall callback value)
    (wrong-type-argument (cons value condition))))

(defun nelisp-test-eln-catch (tag callback value)
  (catch tag (funcall callback value)))

(defun nelisp-test-eln-cleanup (callback cleanup value)
  (unwind-protect (funcall callback value)
    (funcall cleanup value)))

(defun nelisp-test-eln-pass (callback value)
  (funcall callback value))

(defun nelisp-test-eln-assigned (callback initial value)
  (condition-case nil
      (progn (setq initial value) (funcall callback initial))
    (wrong-type-argument initial)))

(defun nelisp-test-eln-owned (create check raise)
  (let ((value (funcall create)))
    (condition-case nil (funcall raise)
      (wrong-type-argument (funcall check value)))))
