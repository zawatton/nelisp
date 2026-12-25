;;; nelisp-mcu-aot-lists.el --- Lisp list helpers for AVR AOT -*- lexical-binding: t; -*-

(defconst nelisp-mcu-aot-list-library
  '((defun nelisp-mcu-list1 (a) (cons a nil))
    (defun nelisp-mcu-list2 (a b) (cons a (cons b nil)))
    (defun nelisp-mcu-list3 (a b c) (cons a (cons b (cons c nil))))
    (defun nelisp-mcu-length (xs)
      (let ((n 0)) (while xs (setq n (+ n 1) xs (cdr xs))) n))
    (defun nelisp-mcu-nth (n xs)
      (while (> n 0) (setq xs (cdr xs) n (- n 1))) (car xs))
    (defun nelisp-mcu-reverse (xs)
      (let ((out nil)) (while xs (setq out (cons (car xs) out) xs (cdr xs))) out))
    (defun nelisp-mcu-nreverse (xs)
      (let ((out nil) (next nil))
        (while xs (setq next (cdr xs)) (setcdr xs out) (setq out xs xs next)) out))
    (defun nelisp-mcu-append-copy (xs tail)
      (if xs (cons (car xs) (nelisp-mcu-append-copy (cdr xs) tail)) tail))
    (defun nelisp-mcu-append (xs ys)
      (nelisp-mcu-append-copy xs ys)))
  "Pure Lisp helper forms for small list workloads.")

(provide 'nelisp-mcu-aot-lists)
;;; nelisp-mcu-aot-lists.el ends here
