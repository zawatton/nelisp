;;; par-elt-improper-datum.el --- error data of nth and elt on improper lists  -*- lexical-binding: t -*-
;; GNU: the functions name the whole list (CHECK_LIST_END); the byte ops Bnth and Belt walk a small
;; index themselves and name the tail they reach (CAR).
(require 'bytecomp)
(let ((byte-compile-warnings nil))
  (dolist (f '((lambda (n l) (nth n l)) (lambda (n l) (elt l n)) (lambda (n l) (nthcdr n l))
               (lambda (n l) (car (nthcdr n l)))))
    (let ((c (byte-compile f)) (e (eval f t)))
      (dolist (l (list '(1 . 2) '(1 2 . 3) '(1 2) nil (append (make-list 130 0) 7)))
        (dolist (n '(0 1 2 3 127 128 129 130 131 -1))
          (dolist (g (list e c))
            (let ((r (condition-case err (list 'ok (funcall g n l)) (error err))))
              (princ (format "%s %s %s\n" (if (eq g e) "function" "byte") n
                             (let ((s (prin1-to-string r))) (if (> (length s) 80) (format "%s... %d" (substring s 0 60) (length s)) s)))))))))))
