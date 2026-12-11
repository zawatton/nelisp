;;; par-bcinterp-callframes.el --- Bytecode call frame semantics -*- lexical-binding: t; -*-

(require 'bytecomp)

(defun par-bcf3-compile (form)
  (let ((old-warnings byte-compile-warnings))
    (unwind-protect
        (progn
          (setq byte-compile-warnings nil)
          (let ((fn (byte-compile form)))
            (unless (byte-code-function-p fn)
              (error "expected GNU bytecode: %S" form))
            fn))
      (setq byte-compile-warnings old-warnings))))

(defvar par-bcf3-local 'default-value)
(fset 'par-bcf3-exact (par-bcf3-compile '(lambda (a b) (list a b))))
(fset 'par-bcf3-exact5 (par-bcf3-compile '(lambda (a b c d e) (list a b c d e))))
(fset 'par-bcf3-optional (par-bcf3-compile '(lambda (a &optional b) (list a b))))
(fset 'par-bcf3-rest (par-bcf3-compile '(lambda (a &rest rest) (cons a rest))))
(fset 'par-bcf3-local-read (par-bcf3-compile '(lambda () par-bcf3-local)))

(let ((call (par-bcf3-compile
             '(lambda ()
                (list (par-bcf3-exact 'x 'y)
                      (par-bcf3-exact5 'a 'b 'c 'd 'e)
                      (par-bcf3-optional 'x)
                      (par-bcf3-optional 'x 'y)
                      (par-bcf3-rest 'x 'y 'z))))))
  (prin1 (list 'frame-shapes (funcall call)))
  (terpri)
  (fset 'par-bcf3-exact (par-bcf3-compile '(lambda (a b) (cons b a))))
  (prin1 (list 'redefinition (funcall call)))
  (terpri))

(let ((left (generate-new-buffer " *par-bcf3-left*"))
      (right (generate-new-buffer " *par-bcf3-right*")))
  (unwind-protect
      (progn
        (with-current-buffer left
          (make-local-variable 'par-bcf3-local)
          (setq par-bcf3-local 'left-value))
        (with-current-buffer right
          (make-local-variable 'par-bcf3-local)
          (setq par-bcf3-local 'right-value))
        (let ((reader (par-bcf3-compile '(lambda () (par-bcf3-local-read)))))
          (prin1 (list 'buffer-local
                       (with-current-buffer left (funcall reader))
                       (with-current-buffer right (funcall reader))))
          (terpri)))
    (when (buffer-live-p left) (kill-buffer left))
    (when (buffer-live-p right) (kill-buffer right))))

;;; par-bcinterp-callframes.el ends here
