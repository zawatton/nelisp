;;; nemacs-runtime-dump-compact.el --- Trim private image data -*- lexical-binding: t; -*-

;; The generated expanders for these private constructors build syntax.
;; Their environments contain the bootstrap's local special declarations,
;; but do not capture any values. Keep the wrappers and body keys in place.
(dolist (name '(nelisp-ec-marker--make-raw--cmacro))
  (when (and (fboundp name) (fboundp 'nelisp--closure-cons))
    (let* ((closure (nelisp--closure-cons (symbol-function name)))
           (env (cadr closure)))
      (when (and (consp env) (proper-list-p env)
                 (cl-every (lambda (marker) (and marker (symbolp marker))) env)
                 (null (gethash (nthcdr 3 closure) nelisp--fx-table)))
        (let ((symbols (make-hash-table :test 'eq))
              (forms (cddr closure)))
          ;; Include quoted data, since the generated expander can inspect it.
          (while forms
            (let ((form (pop forms)))
              (cond ((consp form)
                     (push (car form) forms)
                     (push (cdr form) forms))
                    ((vectorp form)
                     (dotimes (i (length form)) (push (aref form i) forms)))
                    ((symbolp form) (puthash form t symbols)))))
          (let ((used (cl-remove-if-not
                       (lambda (marker) (or (eq marker t) (gethash marker symbols)))
                       env)))
            (setcar (cdr closure) (or used (list t)))))))))
