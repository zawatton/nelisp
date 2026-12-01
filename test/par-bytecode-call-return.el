;;; par-bytecode-call-return.el --- Live operators and nested returns -*- lexical-binding: t; -*-

(defvar par-bytecode-return-special 'outside)

(defun par-bytecode-return-target (x) (list 'first x))

(defun par-bytecode-return-call (x)
  (list (par-bytecode-return-target x)
        (progn
          (fset 'par-bytecode-return-target (lambda (v) (list 'next v)))
          (par-bytecode-return-target x))))

(defun par-bytecode-return-inner (mode)
  (let ((par-bytecode-return-special 'inside))
    (unwind-protect
        (cond ((eq mode 'throw) (throw 'result 'caught))
              ((eq mode 'signal) (signal 'error '(caught)))
              (t (list par-bytecode-return-special)))
      (setq par-bytecode-return-special (list par-bytecode-return-special)))))

(defun par-bytecode-return-outer (mode)
  (list (condition-case err
            (catch 'result (par-bytecode-return-inner mode))
          (error (cadr err)))
        par-bytecode-return-special))

(prin1 (par-bytecode-return-call 7))
(terpri)
(dolist (mode '(normal throw signal))
  (prin1 (par-bytecode-return-outer mode))
  (terpri))

(let ((call (make-byte-code 257 (unibyte-string 192 33 135)
                            '[(argument)] 2)))
  (prin1 (list (funcall call (symbol-function 'car))
               (funcall call (symbol-function 'list))))
  (terpri))
