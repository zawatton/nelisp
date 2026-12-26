;;; par-print-depth.el --- the nesting limits of the printer and `equal' -*- lexical-binding: t; -*-

(defun nest (n) (let (r) (dotimes (_ n) (setq r (list r))) r))
(defun nestv (n) (let (r) (dotimes (_ n) (setq r (vector r))) r))
(dolist (n '(10 100 150 190 199 200 201 202 250 1000))
  (let ((a (nest n)) (b (nest n)) (c (nestv n)) (d (nestv n)))
    (princ (format "%d %S %S %S %S %S\n" n
                   (condition-case e (equal a b) (error e))
                   (condition-case e (equal c d) (error e))
                   (condition-case e (length (prin1-to-string a)) (error e))
                   (condition-case e (length (format "%S" c)) (error e))
                   (condition-case e (consp (car (read-from-string (concat (make-string n ?\() (make-string n ?\))))))
                     (error e))))))
(let ((x (list 1 2)))
  (setcar x x)
  (princ (format "%S\n" x))
  (setcdr x x)
  (princ (format "%S\n" x)))
(let ((print-circle t)) (princ (format "%d\n" (length (prin1-to-string (nest 300))))))
