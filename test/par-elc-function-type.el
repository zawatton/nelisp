;;; par-elc-function-type.el --- Byte-code function identity -*- lexical-binding: t; -*-

(require 'bytecomp)

(let* ((dir (make-temp-file "par-elc-function-type-" t))
       (source (expand-file-name "fixture.el" dir))
       (compiled (concat source "c")))
  (unwind-protect
      (progn
        (with-temp-file source
          (insert ";;; -*- lexical-binding: t; -*-\n"
                  "(defun par-elc-function-type--fixture (x) (+ x 3))\n"))
        (unless (byte-compile-file source)
          (error "Could not compile the test fixture"))
        (load compiled nil t t)
        (prin1 (list 'loaded
                     (byte-code-function-p
                      (symbol-function 'par-elc-function-type--fixture))))
        (terpri)
        (let ((result 0))
          (dotimes (_ 3000)
            (setq result (par-elc-function-type--fixture result)))
          (prin1 (list 'after-3000 result
                       (byte-code-function-p
                        (symbol-function 'par-elc-function-type--fixture))))
          (terpri))
        ;; Negative control: loading the same definition from source changes
        ;; its representation, even though its return value is identical.
        (load source nil t t)
        (prin1 (list 'source (par-elc-function-type--fixture 0)
                     (byte-code-function-p
                      (symbol-function 'par-elc-function-type--fixture))))
        (terpri))
    (fmakunbound 'par-elc-function-type--fixture)
    (delete-directory dir t)))
