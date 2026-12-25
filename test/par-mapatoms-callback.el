;;; par-mapatoms-callback.el --- Full obarray callbacks -*- lexical-binding: t; -*-

(let ((array (obarray-make)))
  (dolist (name '("par-mapatoms-alpha" "par-mapatoms-beta" "nil" "t"))
    (intern name array))
  (let ((step (byte-compile
               (lambda (array)
                 (let ((obarray array) seen)
                   (list 'private
                         (mapatoms (lambda (symbol)
                                     (push (symbol-name symbol) seen))
                                   nil)
                         (sort seen #'string<)))))))
    (prin1 (funcall step array))
    (terpri))
  (dolist (table (list obarray array (obarray-make)))
    (prin1 (list 'string-callback
                 (condition-case err
                     (mapatoms "par-mapatoms" table)
                   (error err))))
    (terpri)))
