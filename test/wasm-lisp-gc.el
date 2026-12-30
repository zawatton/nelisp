;;; -*- lexical-binding: t; -*-
;; A stress of the collector: far more is allocated than the module keeps,
;; and everything kept is checked afterwards.  Compared between GNU,
;; NeLisp and the wasm module.

(defmacro nlw-test (form)
  `(progn (prin1 (condition-case e ,form (error e))) (terpri)))
(require 'cl-lib)

(cl-defstruct nlw-node name next)
(defvar nlw-special nil)

(defun nlw-churn (n)
  "Allocate garbage of every kind N times."
  (let ((i 0) (last nil))
    (while (< i n)
      (setq last (list (make-string 1000 ?a)
                       (vector i (cons i i) 1.5)
                       (* i 1000000000000000000000)
                       (lambda () i)
                       (make-nlw-node :name (number-to-string i))))
      (setq i (1+ i)))
    (length last)))

(defun nlw-long-list (n)
  (let ((l nil))
    (while (> n 0)
      (setq l (cons n l))
      (setq n (1- n)))
    l))

(defun nlw-sum (l)
  (let ((s 0))
    (while l
      (setq s (+ s (car l)))
      (setq l (cdr l)))
    s))

(defvar nlw-kept-list (nlw-long-list 20000))
(defvar nlw-kept-vector (vector (concat "ab" "cd") (expt 2 100) 2.5 (make-nlw-node :name "kept")))
(defvar nlw-kept-table (make-hash-table))
(defvar nlw-kept-keys nil)
(defvar nlw-kept-closures nil)

(nlw-test (let ((i 0))
            (while (< i 200)
              (let ((key (cons i i)))
                (puthash key (number-to-string i) nlw-kept-table)
                (push key nlw-kept-keys))
              (push (let ((x (list i))) (lambda () (car x))) nlw-kept-closures)
              (intern (concat "nlw-sym-" (number-to-string i)))
              (set (intern (concat "nlw-sym-" (number-to-string i))) (list 'value i))
              (setq i (1+ i)))
            (hash-table-count nlw-kept-table)))

(nlw-test (nlw-churn 20000))
(nlw-test (list (length nlw-kept-list) (nlw-sum nlw-kept-list)))
(nlw-test nlw-kept-vector)
(nlw-test (let ((sum 0) (bad 0))
            (dolist (key nlw-kept-keys)
              (unless (equal (gethash key nlw-kept-table) (number-to-string (car key)))
                (setq bad (1+ bad))))
            (dolist (f nlw-kept-closures)
              (setq sum (+ sum (funcall f))))
            (list bad sum (symbol-value (intern "nlw-sym-123")))))

;; Values in flight while cleanups allocate.
(defun nlw-leave (n)
  (if (= n 0)
      (throw 'out (list (concat "thr" "own") (expt 3 80)))
    (let ((held (make-string 5 ?h)))
      (unwind-protect
          (nlw-leave (1- n))
        (nlw-churn 100)
        (unless (equal held "hhhhh") (error "lost %s" held))))))
(nlw-test (catch 'out (nlw-leave 20)))
(nlw-test (condition-case err
              (unwind-protect (signal 'error (list (make-string 3 ?e) (vector 1 2)))
                (nlw-churn 500))
            (error err)))
(nlw-test (let ((r (unwind-protect (list (make-string 3 ?v) 7) (nlw-churn 500))))
            r))
(nlw-test (condition-case nil
              (catch 'a
                (unwind-protect (throw 'a (list 1 (concat "x" "y")))
                  (catch 'b (throw 'b (nlw-long-list 100)))
                  (nlw-churn 200)))
            (error 'no)))
(nlw-test (let ((nlw-special (list (concat "dyn" "amic"))))
            (nlw-churn 500)
            nlw-special))

;; Temporaries of one call, each made while the earlier ones are held.
(nlw-test (let ((l nil) (i 0))
            (while (< i 300)
              (push (list (concat "a" "b") (number-to-string i) (cons (vector i) (* 1.0 i))
                          (nlw-churn 2))
                    l)
              (setq i (1+ i)))
            (list (car l) (nth 299 l) (length l))))
(nlw-test (let ((l (sort (mapcar (lambda (i) (% (* i 7919) 10007)) (nlw-long-list 3000)) #'>)))
            (list (length l) (car l) (nth 1500 l) (nlw-sum l))))
(nlw-test (let ((v (make-vector 1000 nil)) (i 0))
            (while (< i 100000)
              (aset v (% i 1000) (list i (number-to-string i)))
              (setq i (1+ i)))
            (list (aref v 0) (aref v 999))))
