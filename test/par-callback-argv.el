;;; par-callback-argv.el --- callback values and function cells -*- lexical-binding: t; -*-

(defun par-callback-row (label value)
  (prin1 (list label value))
  (terpri))

(defun par-callback-invoke (fn a b)
  (list (funcall fn a b) (apply fn a (list b))))

(let* ((call (byte-compile #'par-callback-invoke))
       (test (lambda (a b) (equal a b)))
       (compiled (byte-compile test))
       (subr (symbol-function 'equal)))
  (par-callback-row 'callable-values
                    (mapcar (lambda (fn) (funcall call fn "x" "x"))
                            (list 'equal subr test compiled)))
  (par-callback-row 'assoc-values
                    (mapcar (lambda (fn) (assoc "b" '(skip ("a" . 1) ("b" . 2)) fn))
                            (list 'equal subr test compiled #'string=))))

(unwind-protect
    (progn
      (fset 'par-callback-test
            (lambda (_a _b)
              (fset 'par-callback-test (lambda (a b) (eq a b)))
              nil))
      (par-callback-row 'assoc-live-cell
                        (assoc 'b '((a . 1) (b . 2)) 'par-callback-test))
      (fset 'par-callback-test (lambda (_a _b) t))
      (let ((call #'par-callback-invoke))
        (par-callback-row 'fset
                          (list (funcall call 'par-callback-test 'a 'b)
                                (progn (fset 'par-callback-test #'eq)
                                       (funcall call 'par-callback-test 'a 'b))))))
  (fmakunbound 'par-callback-test))

(par-callback-row 'assoc-special
                  (condition-case err
                      (assoc 'x '((x)) 'if)
                    (error (car err))))

(let ((ring (list (cons 'a 1)))
      (calls 0))
  (setcdr ring ring)
  (par-callback-row
   'assoc-cycle
   (condition-case err
       ;; Bound the counter so the unfixed runtime also completes.
       (assoc 'x ring (lambda (&rest _) (> (setq calls (1+ calls)) 6)))
     (error (list (car err) calls)))))

(let ((saved (symbol-value 'features)))
  (unwind-protect
      (progn
        (set 'features '(par-callback-feature))
        (put 'par-callback-feature 'subfeatures '((one) two))
        (let ((check (byte-compile (lambda (f sub) (featurep f sub)))))
          (par-callback-row 'featurep
                            (list (funcall check 'par-callback-feature nil)
                                  (funcall check 'par-callback-feature '(one))
                                  (funcall check 'par-callback-feature 'missing)
                                  (funcall check 'missing 'two)))))
    (set 'features saved)
    (put 'par-callback-feature 'subfeatures nil)))

(let ((saved (symbol-value 'features)))
  (unwind-protect
      (progn
        (set 'features '(par-callback-feature . malformed))
        (par-callback-row
         'featurep-dotted-registry
         (list (featurep 'par-callback-feature)
               (condition-case err
                   (featurep 'missing)
                 (error err)))))
    (set 'features saved)))

(let ((seen nil))
  (par-callback-row
   'mapc-rebinding
   (unwind-protect
       (progn
         (fset 'par-callback-map
               (lambda (x)
                 (push x seen)
                 (fset 'par-callback-map (lambda (y) (push (- y) seen)))))
         (mapc 'par-callback-map '(1 2 3))
         (nreverse seen))
     (fmakunbound 'par-callback-map))))

(let ((strings (list "b" "c" "a")))
  (par-callback-row 'sort-subr
                    (sort strings (indirect-function 'string<))))

(unwind-protect
    (progn
      (fset 'par-sort-target #'string<)
      (fset 'par-sort-alias 'par-sort-target)
      (par-callback-row
       'sort-frozen-alias
       (sort '("b" "a" "c") :lessp 'par-sort-alias
             :key (lambda (x)
                    (fset 'par-sort-target #'string>)
                    x))))
  (fmakunbound 'par-sort-alias)
  (fmakunbound 'par-sort-target))
