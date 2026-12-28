;;; par-mapconcat-fns.el --- mapconcat over functions, sequences and separators -*- lexical-binding: t; -*-

(setq print-escape-newlines t text-quoting-style 'curve)

(defun par-mc-up (x) (if (stringp x) (upcase x) x))
(defun par-mc-show (label form)
  (princ (format "%s => " label))
  (prin1 (condition-case err
             (let ((print-circle nil)) (funcall form))
           (error (list 'error (car err) (cdr err)))))
  (terpri))

(defvar par-mc-fns
  (list (cons 'lambda (lambda (x) x))
        (cons 'bytecode (byte-compile (lambda (x) (if (integerp x) (number-to-string x) x))))
        '(identity . identity)
        '(up . par-mc-up)
        '(upcase . upcase)
        '(symbol-name . symbol-name)
        '(number . number-to-string)
        '(list . list)
        '(ignore . ignore)
        (cons 'vector (lambda (x) (vector (if (characterp x) x ?v))))
        (cons 'prop (lambda (x) (propertize (format "%s" x) 'face 'bold)))
        '(undefined . par-mc-undefined)
        '(nonfunction . 7)))

(defvar par-mc-seqs
  (list nil (list "a") (list "a" "bb" "ccc") (list "é" "日本" "x")
        (list (propertize "ab" 'p 1) "c" (propertize "d" 'q 2))
        (list 'a 'bb) (list 1 2 3) (list "a" 2) (list nil "b")
        [] ["a" "b"] "" "abc" "é日" (propertize "xy" 'p 1)
        (string-to-multibyte "ab") (unibyte-string 200 201)
        (bool-vector t nil) (cons "a" "b") 'sym 7))

(defvar par-mc-seps
  (list 'omit nil "" " " ", " "é" (propertize "-" 's 3) [] [?- ?-] '(?+) ?c 'sym
        (unibyte-string 233)))

(dolist (fn par-mc-fns)
  (let ((i 0))
    (dolist (seq par-mc-seqs)
      (let ((j 0))
        (dolist (sep par-mc-seps)
          (par-mc-show
           (format "%s %d %d" (car fn) i j)
           (lambda ()
             (let ((r (if (eq sep 'omit)
                          (mapconcat (cdr fn) seq)
                        (mapconcat (cdr fn) seq sep))))
               (list r (multibyte-string-p r)))))
          (setq j (1+ j))))
      (setq i (1+ i)))))

;; FN changes the sequence it is mapped over.
;; GNU concatenates the unfilled slots when the list is shortened: the error
;; data is whatever was there, so only the symbol is compared.
(par-mc-show "shorten" (lambda ()
  (let ((l (list "a" "b" "c" "d")))
    (condition-case e (mapconcat (lambda (x) (setcdr (cdr l) nil) x) l ",")
      (wrong-type-argument (car e))))))
(par-mc-show "lengthen" (lambda ()
  (let ((l (list "a" "b")) (n 0))
    (list (mapconcat (lambda (x) (setq n (1+ n)) (nconc l (list "z")) x) l ",") n))))
(par-mc-show "live-car" (lambda ()
  (let ((l (list "a" "b" "c")))
    (mapconcat (lambda (x) (when (cdr l) (setcar (cdr l) "Z")) x) l ","))))
(par-mc-show "live-vector" (lambda ()
  (let ((v (vector "a" "b" "c")))
    (mapconcat (lambda (x) (aset v 2 "Z") x) v ","))))
(par-mc-show "live-string" (lambda ()
  (let ((s (copy-sequence "abc")))
    (mapconcat (lambda (x) (aset s 2 ?Z) (string x)) s ","))))
(par-mc-show "circular" (lambda ()
  (let ((l (list "a" "b"))) (setcdr (cdr l) l) (condition-case e (mapconcat #'identity l) (circular-list (car e))))))
(par-mc-show "match-data" (lambda ()
  (string-match "b+" "abbc")
  (list (mapconcat (lambda (x) x) (list "a" "b") ",") (match-data))))
(par-mc-show "too-few" (lambda () (apply #'mapconcat (list #'identity))))
(par-mc-show "too-many" (lambda () (apply #'mapconcat (list #'identity nil "" 1))))
