;;; par-prim1-bits.el --- Integer bit operation routes -*- lexical-binding: t; -*-

(require 'bytecomp)

;; The installed lsh row is also a native Lisp caller of ash and logand.
(when (fboundp 'nelisp-nc-select)
  (nelisp--fx-register 'lsh)
  (unless (nelisp-nc-select 'lsh 'native)
    (error "Missing native lsh row")))

(defun par-prim1-report (case)
  (prin1 case)
  (terpri))

(defun par-prim1-result (call args)
  (condition-case err
      (apply call args)
    (wrong-number-of-arguments (list (car err) (nth 2 err)))
    (wrong-type-argument
     (list (car err) (cadr err)
           (if (markerp (nth 2 err)) 'marker (nth 2 err))))
    (args-out-of-range err)
    (overflow-error (car err))))

(let* ((byte-compile-warnings nil)
       (large (1+ most-positive-fixnum))
       (edges (list most-negative-fixnum (1+ most-negative-fixnum)
                    -17 -1 0 1 17 (1- most-positive-fixnum)
                    most-positive-fixnum large (- -1 large)))
       (counts (list most-negative-fixnum -128 -65 -64 -63 -62 -61 -3 -1
                     0 1 3 60 61 62 63 64 65 128))
       (seed 1729)
       (marker (make-marker)))
  (with-temp-buffer
    (insert "marker")
    (set-marker marker 3 (current-buffer))
    (dolist (op '(ash lsh logand logior logxor lognot logcount))
      (let* ((unary (memq op '(lognot logcount)))
             (argv (if unary '(a) '(a b)))
             (form `(lambda ,argv (,op ,@argv)))
             (tree (eval form t))
             (bc (byte-compile form)))
        (dolist (x edges)
          (par-prim1-report
           (list op x
                 (mapcar
                  (lambda (y)
                    (let* ((args (if unary (list x) (list x y)))
                           (expected (par-prim1-result tree args))
                           (compiled (par-prim1-result bc args))
                           (applied (par-prim1-result op args)))
                      (if (and (equal expected compiled) (equal expected applied))
                          compiled
                        (list 'route-mismatch expected compiled applied))))
                  (cond (unary '(nil))
                        ((memq op '(ash lsh)) counts)
                        (t edges))))))
        (dotimes (_ 24)
          (setq seed (% (+ (* 48271 seed) 1) 2147483647))
          (let ((a (- seed 1073741824))
                (b (if (memq op '(ash lsh))
                       (- (% seed 145) 72)
                     (- 1073741824 (% (* 17 seed) 2147483647)))))
            (par-prim1-report
             (list op 'random
                   (if unary (funcall bc a) (funcall bc a b))))))
        (let ((cases
               (if unary
                   (list (list marker) '(1.5) '(t) nil '(1 2))
                 (list (list marker 1) (list -1 marker)
                       '(1 t) '(-1 t) '(-1.5 t) '(t 1) '(1 1.5)
                       '(1) nil '(1 2 4) (list 1 large 3)))))
          (dolist (args cases)
            (let* ((argforms (mapcar (lambda (arg)
                                      (list 'quote arg)) args))
                   (call (byte-compile `(lambda () (,op ,@argforms)))))
              (let ((direct (par-prim1-result call nil))
                    (applied (par-prim1-result op args)))
                (if (and (memq op '(logior logxor)) (memq marker args))
                    ;; r178's reference route rejects these markers, while
                    ;; GNU converts them. Check the reference result in both
                    ;; routes so accepting a marker as a fixnum fails.
                    (let* ((first (eq (car args) marker))
                           (expected
                            (if (fboundp 'nelisp--vmproto-mode)
                                (list 'wrong-type-argument
                                      (if first 'integer-or-marker-p 'number-or-marker-p)
                                      'marker)
                              (if (eq op 'logior)
                                  (if first 3 -1)
                                (if first 2 -4)))))
                      (par-prim1-report
                       (list op 'marker-decline (equal direct expected)
                             (equal applied expected))))
                  (par-prim1-report (list op 'decline direct applied)))))))
        (let* ((call (byte-compile (if unary
                                       '(lambda (f a) (funcall f a))
                                     '(lambda (f a b) (funcall f a b)))))
               (apply-call (byte-compile '(lambda (f args) (apply f args))))
               (args (if unary (list most-negative-fixnum)
                       (list most-negative-fixnum -3))))
          (par-prim1-report
           (list op 'indirect
                 (apply call op args)
                 (apply call (symbol-function op) args)
                 (funcall apply-call op args))))
        (when (eq op 'ash)
          (dolist (case (list (list 1 large 'overflow-error)
                              (list 0 large 0)
                              (list -1 (- -1 large) -1)))
            (let* ((args (list (nth 0 case) (nth 1 case)))
                   ;; The r178 reference rejects bignum counts of either sign.
                   (expected (if (fboundp 'nelisp--vmproto-mode)
                                 (list 'wrong-type-argument 'integerp (cadr args))
                               (nth 2 case))))
              (par-prim1-report
               (list op 'bignum-count-decline
                     (equal (par-prim1-result bc args) expected)
                     (equal (par-prim1-result op args) expected))))))
        (when unary
          (par-prim1-report (list op 'mapcar (mapcar op edges))))
        (let ((advice (if unary (lambda (_a) 198) (lambda (_a _b) 198)))
              (args (if unary '(47) '(47 2)))
              (original (symbol-function op)))
          (unwind-protect
              (progn
                (advice-add op :override advice)
                (par-prim1-report (list op 'advice (apply bc args) (apply op args)))
                (advice-remove op advice)
                (fset op advice)
                (par-prim1-report (list op 'fset (apply bc args) (apply op args))))
            (advice-remove op advice)
            (fset op original)))))))
