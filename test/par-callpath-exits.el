;;; par-callpath-exits.el --- Conditions, throw and debugger frames -*- lexical-binding: t; -*-

(require 'debug)

(defconst par-callpath-exits-call
  (make-byte-code 514 (unibyte-string 33 135) [] 3))

(defun par-callpath-exits-fx (value)
  (symbol-name value))

(defun par-callpath-exits-throw (value)
  (throw 'par-callpath-exits-done (symbol-name value)))

(defun par-callpath-exits-throw-fx (value)
  (par-callpath-exits-throw value))

(dolist (caller (list (lambda (value)
                       (funcall par-callpath-exits-call 'par-callpath-exits-throw value))
                     #'par-callpath-exits-throw-fx))
  (let ((cleaned nil))
    (prin1
     (list 'throw
           (catch 'par-callpath-exits-done
             (unwind-protect (funcall caller 'payload)
               (setq cleaned t)))
           cleaned))
    (terpri)))

(dolist (caller (list (lambda (value) (funcall par-callpath-exits-call 'symbol-name value))
                      #'par-callpath-exits-fx))
  (prin1
   (list 'condition (funcall caller 'valid)
         (condition-case err (funcall caller 17)
           (wrong-type-argument err))))
  (terpri))

(let* ((debug-on-error t)
       (entered nil)
       (debugger (lambda (&rest reason) (setq entered (car reason)))))
  (prin1
   (list 'debug-on-error
         (condition-case err
             (funcall par-callpath-exits-call 'symbol-name 17)
           (wrong-type-argument err))
         entered))
  (terpri))

(defalias 'par-callpath-exits-identity
  (make-byte-code 257 (unibyte-string 135) [] 1))

(defun par-callpath-exits-entry-fx (value)
  (par-callpath-exits-identity value))

(dolist (caller (list (lambda (value)
                       (funcall par-callpath-exits-call 'par-callpath-exits-identity value))
                     #'par-callpath-exits-entry-fx))
  (let* (entered
         (debugger (lambda (&rest reason) (setq entered (car reason)))))
    (unwind-protect
        (progn
          (funcall caller 'payload)
          (debug-on-entry 'par-callpath-exits-identity)
          (let ((result (funcall caller 'payload)))
            (prin1 (list 'entry entered result))
            (terpri)))
      (cancel-debug-on-entry 'par-callpath-exits-identity))))
