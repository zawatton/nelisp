;;; par-bcinterp-fusion.el --- Hot bytecode opcode semantics -*- lexical-binding: t; -*-

(require 'bytecomp)

(defun par-bcf-compiled (form)
  (let ((old-warnings byte-compile-warnings))
    (unwind-protect
        (progn
          (setq byte-compile-warnings nil)
          (let ((fn (byte-compile form)))
            (unless (byte-code-function-p fn)
              (error "expected GNU bytecode: %S" form))
            fn))
      (setq byte-compile-warnings old-warnings))))

;; Raw GNU 31.1 bytecode keeps the opcode and its following branch explicit.
(let* ((same (make-symbol "par-bcf-same"))
       (other (make-symbol "par-bcf-other"))
       (eq-code (unibyte-string 192 193 61 131 8 0 194 135 195 135))
       (eq-true (make-byte-code 0 eq-code (vector same same 'yes 'no) 2))
       (eq-false (make-byte-code 0 eq-code (vector same other 'yes 'no) 2))
       (car (make-byte-code 0 (unibyte-string 192 64 135) '[(a . b)] 1))
       (cdr (make-byte-code 0 (unibyte-string 192 65 135) '[(a . b)] 1))
       (car-cdr (make-byte-code 0 (unibyte-string 192 64 65 135)
                                '[((a . b) . c)] 1))
       (cdr-cdr (make-byte-code 0 (unibyte-string 192 65 65 135)
                                '[(a . (c . d))] 1))
       (dup (make-byte-code 0 (unibyte-string 192 137 61 135)
                           (vector same) 2)))
  (prin1 (list 'raw-opcodes (funcall eq-true) (funcall eq-false)
               (funcall car) (funcall cdr) (funcall car-cdr)
               (funcall cdr-cdr) (funcall dup)))
  (terpri))

(let* ((pair (cons 'same nil))
       (other-pair (cons 'same nil))
       (symbol (make-symbol "par-bcf-symbol"))
       (other-symbol (make-symbol "par-bcf-symbol"))
       (text (copy-sequence "same"))
       (other-text (copy-sequence "same"))
       (base 1.25)
       (float ( + base 0.0))
       (other-float (+ base 1.0))
       (eq-code (unibyte-string 192 193 61 135)))
  (prin1
   (list 'eq-identity
         (funcall (make-byte-code 0 eq-code (vector pair pair) 2))
         (funcall (make-byte-code 0 eq-code (vector pair other-pair) 2))
         (funcall (make-byte-code 0 eq-code (vector symbol symbol) 2))
         (funcall (make-byte-code 0 eq-code (vector symbol other-symbol) 2))
         (funcall (make-byte-code 0 eq-code (vector text other-text) 2))
         (funcall (make-byte-code 0 eq-code (vector float other-float) 2))))
  (terpri))

;; Paired access keeps GNU's nil and type-error boundaries. The type error
;; from the second accessor must occur after the first result is committed.
(prin1
 (list 'access-errors
       (funcall (make-byte-code 0 (unibyte-string 192 64 135) [nil] 1))
       (funcall (make-byte-code 0 (unibyte-string 192 65 135) [nil] 1))
       (condition-case err
           (funcall (make-byte-code 0 (unibyte-string 192 64 135) [17] 1))
         (wrong-type-argument (car err)))
       (condition-case err
           (funcall (make-byte-code 0 (unibyte-string 192 65 135) [17] 1))
         (wrong-type-argument (car err)))
       (condition-case err
           (funcall (make-byte-code 0 (unibyte-string 192 64 65 135) [(a . b)] 1))
         (wrong-type-argument (list (car err) (cadr err))))))
(terpri)

(let ((branches '(131 132 133 134))
      (comparisons '(85 86 87 88 89))
      (rows nil))
  (dolist (branch branches)
    (dolist (comparison comparisons)
      (let* ((code (unibyte-string 192 137 1 comparison branch 10 0
                                   193 68 135 194 68 135))
             (true-value (funcall (make-byte-code 0 code
                                                  '[19 :fall :jump] 3)))
             (false-value (funcall (make-byte-code 0 code
                                                   '[20 :fall :jump] 3))))
        (setq rows (cons (list branch comparison true-value false-value) rows)))))
  (prin1 (cons 'branch-stack (nreverse rows)))
  (terpri))

(defvar par-bcf-local 'default-value)
(defun par-bcf-read () par-bcf-local)
(fset 'par-bcf-read (par-bcf-compiled '(lambda () par-bcf-local)))
(let ((left (generate-new-buffer " *par-bcf-left*"))
      (right (generate-new-buffer " *par-bcf-right*")))
  (unwind-protect
      (progn
        (with-current-buffer left
          (make-local-variable 'par-bcf-local)
          (setq par-bcf-local 'left-value))
        (with-current-buffer right
          (make-local-variable 'par-bcf-local)
          (setq par-bcf-local 'right-value))
        (let ((caller (par-bcf-compiled '(lambda () (par-bcf-read))))
              (observe (par-bcf-compiled
                        '(lambda (other)
                           (let ((par-bcf-local 'let-value))
                             (list (par-bcf-read)
                                   (buffer-local-value 'par-bcf-local other)
                                   (with-current-buffer other (par-bcf-read))))))))
          (prin1 (list 'buffer-local
                       (with-current-buffer left (funcall caller))
                       (with-current-buffer right (funcall caller))
                       (with-current-buffer left (funcall observe right))))
          (terpri)
          ;; Rebinding the function cell must reach the new bytecode body.
          (let ((before (with-current-buffer left (funcall caller))))
            (fset 'par-bcf-read
                  (par-bcf-compiled '(lambda () (list 'new par-bcf-local))))
            (with-current-buffer right (setq par-bcf-local 'redefined-right))
            (prin1 (list 'redefinition before
                         (with-current-buffer left (funcall caller))
                         (with-current-buffer right (funcall caller))))
            (terpri))))
    (when (buffer-live-p left) (kill-buffer left))
    (when (buffer-live-p right) (kill-buffer right))))

;;; par-bcinterp-fusion.el ends here
