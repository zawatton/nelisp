;;; -*- lexical-binding: t; -*-
;; interpreted-closure-env-order-oclosure-slots
(require 'oclosure)
(oclosure-define (oct) fst snd)
(defmacro cxdef3-row (label form)
  `(princ (format "%s %S\n" ,label
                  (condition-case e ,form (error e)))))
(cxdef3-row "example"
            (let ((i 44))
              (oct--fst (oclosure-lambda (oct (fst 1) (snd 2)) ()
                          (list fst i snd)))))
(cxdef3-row "neighbor-fst-no-outer"
            (oct--fst (oclosure-lambda (oct (fst 3) (snd 4)) ()
                        (list fst snd))))
(cxdef3-row "neighbor-snd-slot"
            (oct--snd (oclosure-lambda (oct (fst 5) (snd 6)) ()
                        (list fst snd))))
(cxdef3-row "error-not-oclosure" (oct--fst 17))
