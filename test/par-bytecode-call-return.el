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

;; A short caller enters a longer callee and resumes with its own constants.
;; Build the functions at runtime so the source and compiled rows use the
;; same operand stream and cannot be inlined by the batch compiler.
(let* ((long-code (apply #'unibyte-string
                        (append (apply #'append (make-list 25 '(192 136)))
                                '(193 135))))
       (long (make-byte-code 0 long-code '[:discard :callee] 1))
       (middle (make-byte-code 0 (unibyte-string 192 32 193 68 135)
                               (vector long :middle) 2))
       (outer (make-byte-code 0 (unibyte-string 192 32 193 68 135)
                              (vector middle :outer) 2)))
  (prin1 (funcall outer))
  (terpri))

(let* ((first (make-byte-code 257 (unibyte-string 64 135) [] 2))
       (second (make-byte-code 257 (unibyte-string 71 135) [] 2))
       (caller (make-byte-code 0 (unibyte-string 192 193 33 135)
                              '[par-bytecode-return-alias (a b)] 2)))
  (unwind-protect
      (progn
        (fset 'par-bytecode-return-alias 'par-bytecode-return-aliased)
        (fset 'par-bytecode-return-aliased first)
        (prin1 (funcall caller))
        (terpri)
        (fset 'par-bytecode-return-aliased second)
        (prin1 (funcall caller))
        (terpri))
    (fmakunbound 'par-bytecode-return-alias)
    (fmakunbound 'par-bytecode-return-aliased)))

(let ((one (make-byte-code 257 (unibyte-string 192 33 135) '[(x y)] 2))
      (two (make-byte-code 257 (unibyte-string 192 193 34 135) '[x y] 3)))
  (prin1 (list (funcall one (symbol-function 'cdr))
               (funcall one (symbol-function 'identity))
               (funcall two (symbol-function 'list))
               (condition-case err
                   (funcall two (symbol-function 'car))
                 (wrong-number-of-arguments (car err)))))
  (terpri))
