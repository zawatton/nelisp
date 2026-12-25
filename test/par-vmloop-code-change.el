;;; par-vmloop-code-change.el --- aset on the code string and constants of a called byte-code function -*- lexical-binding: t; -*-

(defun par-vcc-warm (f) (let ((i 0) (r nil)) (while (< i 60) (setq r (funcall f) i (1+ i))) r))
(defun par-vcc-out (tag x) (princ (format "%S\n" (list tag x))))

;; 1. change between calls
(let* ((f (make-byte-code 0 (unibyte-string 192 135) [42 43] 1)) (a (par-vcc-warm f)))
  (aset (aref f 1) 0 193)
  (par-vcc-out 'between (list a (funcall f) (par-vcc-warm f))))

;; 2. change from a callee while the function is on the stack (the byte after the call)
(defvar par-vcc-g nil)
(defvar par-vcc-hit nil)
(defun par-vcc-h () (when par-vcc-hit (aset (aref par-vcc-g 1) 3 194)) nil)
(setq par-vcc-g (make-byte-code 0 (unibyte-string 192 32 136 193 135) [par-vcc-h 42 43] 2))
(par-vcc-out 'callee-before (par-vcc-warm par-vcc-g))
(setq par-vcc-hit t)
(par-vcc-out 'callee-during (funcall par-vcc-g))
(setq par-vcc-hit nil)
(par-vcc-out 'callee-after (par-vcc-warm par-vcc-g))

;; 3. one code string shared by two functions with different constants
(let* ((s (unibyte-string 192 135))
       (f1 (make-byte-code 0 s [1 2] 1)) (f2 (make-byte-code 0 s [10 20] 1))
       (a (list (par-vcc-warm f1) (par-vcc-warm f2))))
  (aset s 0 193)
  (par-vcc-out 'shared (list a (funcall f1) (funcall f2) (par-vcc-warm f1) (par-vcc-warm f2))))

;; 4. closures made from one template share the code string
(let* ((proto (make-byte-code 0 (unibyte-string 192 135) [c 9] 1))
       (c1 (make-closure proto 5)) (c2 (make-closure proto 6))
       (a (list (par-vcc-warm c1) (par-vcc-warm c2))))
  (aset (aref proto 1) 0 193)
  (par-vcc-out 'closure (list a (funcall c1) (funcall c2) (par-vcc-warm c1))))

;; 5. fillarray on the code string, then a repair with aset
(let* ((f (make-byte-code 0 (unibyte-string 192 135) [42 43] 1)) (a (par-vcc-warm f)))
  (fillarray (aref f 1) 193)
  (aset (aref f 1) 1 135)
  (par-vcc-out 'fillarray (list a (funcall f) (par-vcc-warm f))))

;; 6. clear-string on the code string, then a repair with aset
(let* ((f (make-byte-code 0 (unibyte-string 192 135) [42 43] 1)) (a (par-vcc-warm f)))
  (clear-string (aref f 1))
  (aset (aref f 1) 0 193) (aset (aref f 1) 1 135)
  (par-vcc-out 'clear-string (list a (funcall f) (par-vcc-warm f))))

;; 7. constants vector: new value, wrong type for a variable reference, wrong type for a call
(defvar par-vcc-var 'var-value)
(let* ((f (make-byte-code 0 (unibyte-string 192 135) [42] 1))
       (v (make-byte-code 0 (unibyte-string 8 135) [par-vcc-var] 1))
       (c (make-byte-code 0 (unibyte-string 192 32 135) [par-vcc-h] 1))
       (a (list (par-vcc-warm f) (par-vcc-warm v) (par-vcc-warm c))))
  (aset (aref f 2) 0 99)
  (aset (aref v 2) 0 5)
  (aset (aref c 2) 0 5)
  (par-vcc-out 'constants
               (list a (par-vcc-warm f)
                     (progn v (quote varref-skipped))
                     (condition-case e (funcall c) (error (car e))))))

;; 8. invalid bytes written into code that is not called while invalid, then repaired (the checked
;;    object must not run the broken bytes; GNU never executes them either)
(defun par-vcc-inval (code consts pos bad good)
  (let* ((f (make-byte-code 0 (apply #'unibyte-string code) consts 2))
         (a (par-vcc-warm f)))
    (aset (aref f 1) pos bad)          ; invalid: not called now
    (aset (aref f 1) pos good)         ; repaired
    (list a (funcall f) (par-vcc-warm f))))
(par-vcc-out 'bad-const-index  (par-vcc-inval '(192 135) [42] 0 200 192))   ; constant 8 of 1
(par-vcc-out 'bad-opcode       (par-vcc-inval '(192 135) [42] 1 255 135))
(par-vcc-out 'bad-jump         (par-vcc-inval '(192 135) [42] 1 130 135))    ; goto without operand
(par-vcc-out 'stack-underflow  (par-vcc-inval '(192 135) [42] 0 135 192))    ; return on an empty stack
(par-vcc-out 'nonlocal-pc      (par-vcc-inval '(193 192 135) [1 2] 0 130 193)) ; jump target
