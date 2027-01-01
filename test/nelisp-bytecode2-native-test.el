;;; nelisp-bytecode2-native-test.el --- native mod and delq leaves -*- lexical-binding: t; -*-

;; The production definitions run on the host with their word accessors mocked.

(require 'ert)
(require 'cl-lib)
(require 'nelisp-bytecode-stackset-fast-test)

(defun b2n--function (name)
  (eval (cons 'lambda
              (cddr (sst--host-form
                     (cl-find-if (lambda (form) (and (eq (car-safe form) 'defun) (eq (cadr form) name)))
                                 nelisp-standalone--applyfn-fast-list-helpers))))
        t))

(defun b2n--mod (a b)
  "Run `wf_mod_w' on A and B; fixnum words carry tag 2.
The stand-in for `nl_fmod_w' answers 0 where the native one declines."
  (cl-letf (((symbol-function 'wf_arg_word) (lambda (args i) (nth i args)))
            ((symbol-function 'nl_fmod_w)
             (lambda (x y)
               (if (and (numberp x) (numberp y) (or (floatp x) (floatp y))
                        ;; Infinite or NaN X, NaN Y and zero Y go to Lisp.
                        (not (and (floatp x) (or (isnan x) (= (abs x) 1.0e+INF))))
                        (not (and (floatp y) (isnan y)))
                        (/= y 0))
                   (mod x y)
                 0)))
            ((symbol-function 'nl_val_tag) (lambda (w) (if (integerp w) 2 0)))
            ((symbol-function 'nl_word_payload) #'identity)
            ((symbol-function 'wf_write_int_w) (lambda (_ v) v))
            ((symbol-function 'alloc-bytes) (lambda (&rest _) 0))
            ((symbol-function 'sexp-write-symbol-lit) (lambda (&rest _) 0))
            ((symbol-function 'wf_delegate_w) (lambda (&rest _) 'delegated)))
    (funcall (b2n--function 'wf_mod_w) (list a b) 0 0)))

(ert-deftest b2n-mod-matches-the-host-on-fixnums ()
  (dolist (a '(0 1 -1 7 -7 8 -8 2305843009213693951 -2305843009213693952))
    (dolist (b '(1 -1 3 -3 1000 -1000 -2305843009213693952))
      (should (equal (b2n--mod a b) (mod a b))))))

(ert-deftest b2n-mod-declines-zero-and-other-types ()
  (should (eq (b2n--mod 1 0) 'delegated))
  ;; A float operand is native now; its zero and non-finite cases are not.
  (should (equal (b2n--mod 1.5 2) 1.5))
  (should (equal (b2n--mod -7 2.0) (mod -7 2.0)))
  (should (eq (b2n--mod 1.5 0) 'delegated))
  (should (eq (b2n--mod 1 0.0) 'delegated))
  (should (eq (b2n--mod 1.0e+INF 2) 'delegated))
  (should (eq (b2n--mod 1.5 'x) 'delegated))
  (should (eq (b2n--mod 1 'x) 'delegated)))

;;; nelisp-bytecode2-native-test.el ends here
