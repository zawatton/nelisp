;;; par-closure-native.el --- closures from native rows  -*- lexical-binding: t; -*-

;; These definitions match the FXIR corpus rows.
(defun fxc-lam-cap (p q r) (lambda (x) (list x r p q)))
(defun fxc-lam-map (l k) (mapcar (lambda (e) (+ e k)) l))
(defun fxc-lam-quoted (a) (lambda () 'a))
(defun fxc-lam-doc () (lambda (x) "Docstring." (interactive "p") x))
(defun fxc-lam-nested (a) (lambda (b) (lambda (c) (list a b c))))

;; Keep the native fixture independent of whether the loaded dolist macro
;; emits an explicit nil result. Both loops bind the element afresh.
(defmacro closure-native-test-dolist (spec &rest body)
  (let ((tail (make-symbol "tail")) (var (car spec)) (list (cadr spec)))
    `(let ((,tail ,list))
       (while ,tail
         (let ((,var (car ,tail)))
           (progn ,@body)
           (setq ,tail (cdr ,tail)))))))
(defun fxc-lam-dolist (l)
  (let ((fs nil))
    (closure-native-test-dolist (e l) (push (lambda () (list e)) fs))
    (mapcar #'funcall fs)))

(defmacro closure-native-test-lambda (&rest body)
  `(lambda () ,@body))

(defun closure-native-test-shared (value)
  (list (closure-native-test-lambda (setq value (1+ value)))
        (closure-native-test-lambda value)))

(require 'oclosure)
(oclosure-define (closure-native-test-type (:predicate closure-native-test-type-p))
  value)

(defun closure-native-test-typed (captured)
  (oclosure-lambda (closure-native-test-type (value captured)) (x)
    (+ x value)))

(defvar closure-native-test-hook nil)

(dolist (name '(fxc-lam-cap fxc-lam-map fxc-lam-quoted fxc-lam-doc fxc-lam-nested
                fxc-lam-dolist closure-native-test-shared closure-native-test-typed))
  (when (fboundp 'nelisp--fx-register)
    (nelisp--fx-register name)
    (when (fboundp 'nelisp-nc--prepare-closures)
      (let* ((fn (nelisp--closure-cons (symbol-function name)))
             (record (gethash (nthcdr 3 fn) nelisp--fx-table)))
        (unless (and (vectorp record) (<= (aref record 1) -16))
          (error "Closure fixture has no native row: %s" name))))))

(let* ((f (fxc-lam-cap 1 2 3))
       (same (fxc-lam-cap 1 2 3))
       (other (fxc-lam-cap 1 2 9))
       (command (fxc-lam-doc))
       (nested (funcall (fxc-lam-nested 1) 2))
       (shared (closure-native-test-shared 10))
       (hook (fxc-lam-quoted nil))
       (typed (closure-native-test-typed 20)))
  ;; Before any callback runs, r29 lacks the prepared records.
  (prin1 (or (not (fboundp 'nelisp--closure-cons))
             (cl-every (lambda (callback)
                         (vectorp (gethash (nthcdr 3 (nelisp--closure-cons callback))
                                           nelisp--fx-table)))
                       (list f command nested (car shared) (cadr shared) hook typed))))
  (terpri)
  ;; Keep the instances alive after their creators return and through GC.
  (garbage-collect)
  (prin1 (list (funcall f 4) (eq f same) (equal f same) (equal f other)
               (fxc-lam-map '(1 2 3) 4) (fxc-lam-dolist '(a b c))
               (let ((callbacks nil))
                 (dolist (e '(a b c)) (push (lambda () (list e)) callbacks))
                 (mapcar #'funcall callbacks))
               (funcall nested 3)))
  (terpri)
  (prin1 (list (funcall (cadr shared)) (funcall (car shared))
               (funcall (cadr shared))))
  (terpri)
  (add-hook 'closure-native-test-hook hook)
  (let ((result (run-hook-with-args-until-success 'closure-native-test-hook))
        (installed (eq hook (car closure-native-test-hook))))
    (remove-hook 'closure-native-test-hook hook)
    (prin1 (list result installed closure-native-test-hook))
    (terpri))
  (prin1 (list (closure-native-test-type-p typed)
               (closure-native-test-type--value typed) (funcall typed 22)))
  (terpri)
  (prin1 (list (commandp command) (interactive-form command)
               (aref command 4) (funcall command 9) command))
  (terpri))
