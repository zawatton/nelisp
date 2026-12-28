(defun emacs-cc-charset--cons-to-unsigned (obj)
  "Port of cons_to_unsigned with UINT_MAX."
  (cond
   ((and (integerp obj) (<= 0 obj #xFFFFFFFF)) obj)
   ((and (floatp obj) (<= 0 obj) (< obj (1+ #xFFFFFFFF))
         (= obj (truncate obj)))
    (truncate obj))
   ((and (consp obj) (integerp (car obj)) (integerp (cdr obj))
         (<= 0 (car obj) #xFFFF) (<= 0 (cdr obj) #xFFFF))
    (logior (ash (car obj) 16) (cdr obj)))
   (t (error "Not an in-range integer, integral float, or cons of integers"))))
