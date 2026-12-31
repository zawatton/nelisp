;;; -*- lexical-binding: t; -*-
;; `string-match' on a multibyte string that goes straight from a primitive to
;; an argument (never stored in a variable).  Its character count comes from
;; the SCHARS cache, so check offsets after new strings, GC and `aset'.
(defun par-rxs1--probe (s)
  (let ((end (length s)))
    (list end
          (string-match "末" s) (match-end 0)
          (string-match "末" s -3) (match-beginning 0)
          (string-match "末" s end)
          (condition-case e (string-match "末" s (1+ end)) (error (car e))))))

(defun par-rxs1--decode (n)
  (decode-coding-string
   (encode-coding-string (concat (make-string n ?あ) "末" (make-string 90 ?a)) 'utf-8)
   'utf-8))

(dolist (n '(1 40 100 3000))
  (princ (format "%d %S\n" n (par-rxs1--probe (par-rxs1--decode n)))))

;; Same byte length, different character count, with a GC in between.
(defun par-rxs1--mixed (wide)
  (decode-coding-string
   (encode-coding-string
    (concat (make-string wide ?あ) (make-string (- 600 (* 3 wide)) ?a) "末") 'utf-8)
   'utf-8))
(dotimes (i 6)
  (princ (format "mixed %S\n" (par-rxs1--probe (par-rxs1--mixed (* 30 i)))))
  (garbage-collect))

;; `aset' changes the text after the count was remembered (GNU 31 allows
;; ASCII over ASCII here).
(defun par-rxs1--aset (s)
  (let ((before (par-rxs1--probe s)))
    (aset s (1- (length s)) ?b)
    (list before (par-rxs1--probe s) (string-match "末" s))))
(princ (format "aset %S\n" (par-rxs1--aset (par-rxs1--decode 200))))
