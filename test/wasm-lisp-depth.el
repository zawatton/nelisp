;;; -*- lexical-binding: t; -*-
;; Recursion beyond `max-lisp-eval-depth' signals GNU's error: compared
;; between GNU, NeLisp and the wasm module.

(defmacro nlw-test (form)
  `(progn (prin1 (condition-case e ,form (error e))) (terpri)))

(defun nlw-down (n) (if (= n 0) 0 (1+ (nlw-down (1- n)))))
(defun nlw-forever (n) (nlw-forever (1+ n)))
(defun nlw-even (n) (if (= n 0) t (nlw-odd (1- n))))
(defun nlw-odd (n) (if (= n 0) nil (nlw-even (1- n))))

(nlw-test (nlw-down 300))
(nlw-test (nlw-down 100000))
(nlw-test (nlw-forever 0))
(nlw-test (nlw-even 100000))
(nlw-test (letrec ((f (lambda (x) (funcall f (cons x nil))))) (funcall f 0)))
(nlw-test (condition-case e (nlw-forever 0) (recursion-error (list 'caught (car e)))))
;; The depth comes back after an exit, however deep it was.
(nlw-test (let ((n 0))
            (dotimes (_ 50)
              (condition-case nil (nlw-forever 0) (excessive-lisp-nesting (setq n (1+ n))))
              (catch 'x (nlw-down 250) (throw 'x nil)))
            (list n (nlw-down 300))))
(nlw-test (let ((cleaned 0))
            (condition-case nil
                (unwind-protect (nlw-forever 0) (setq cleaned (nlw-down 200)))
              (error cleaned))))
(nlw-test (let ((max-lisp-eval-depth 8000)) (nlw-down 2000)))
(nlw-test (nlw-down 2000))
;; Long lists are walked without recursion.
(nlw-test (let ((l (let ((l nil) (i 0)) (while (< i 100000) (setq l (cons i l)) (setq i (1+ i))) l)))
            (list (length (append l nil)) (equal l (append l nil)) (equal l (cons 2 l)))))
