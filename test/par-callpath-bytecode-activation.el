;;; par-callpath-bytecode-activation.el --- Borrowed arguments and activation fallback -*- lexical-binding: t; -*-

(defvar par-callpath-activation-special 'outside)

(defconst par-callpath-activation-call1
  (make-byte-code 514 (unibyte-string 33 135) [] 3))
(defconst par-callpath-activation-call3
  (make-byte-code 1028 (unibyte-string 35 135) [] 4))

(defalias 'par-callpath-activation-live
  (byte-compile
   (lambda (value)
     (let ((saved (backtrace-frame 0 'par-callpath-activation-live)))
       (fset 'par-callpath-activation-live (lambda (new) (list 'new new)))
       (garbage-collect)
       (list 'old (aref value 0) (eq (nth 2 saved) value)
             (nth 1 saved) par-callpath-activation-special)))))

(defun par-callpath-activation-fx (value)
  (par-callpath-activation-live value))

(let ((definition (symbol-function 'par-callpath-activation-live)))
  (dolist (caller (list
                   (lambda (value)
                     (funcall par-callpath-activation-call1 'par-callpath-activation-live value))
                   #'par-callpath-activation-fx))
    (fset 'par-callpath-activation-live definition)
    (let ((par-callpath-activation-special 'inside))
      (prin1 (funcall caller (vector (concat "root" "ed"))))
      (terpri))
    (prin1 (list (funcall caller 'again) par-callpath-activation-special))
    (terpri)))

(defalias 'par-callpath-activation-flexible
  (byte-compile (lambda (first &optional second &rest rest) (list first second rest))))

(defun par-callpath-activation-fx-flexible (a b c)
  (par-callpath-activation-flexible a b c))

(prin1
 (list (funcall par-callpath-activation-call1 'par-callpath-activation-flexible 'head)
       (funcall par-callpath-activation-call3 'par-callpath-activation-flexible 'a 'b 'c)
       (par-callpath-activation-fx-flexible 1 2 3)))
(terpri)
