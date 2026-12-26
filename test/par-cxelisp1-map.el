;;; -*- lexical-binding: t; -*-
(require 'map)
(defconst cx-map-inputs '(nil () (a) (a b a) [a b a] "aba" "λaλ" (unibyte-string ?a ?b ?a) ((1 . 2) 3) bad 42))
(dolist (x cx-map-inputs)
  (dolist (op '(mapcar mapc mapconcat))
    (let ((arg (if (consp x) (copy-tree x) (if (vectorp x) (copy-sequence x) x))))
      (prin1 (list op x
        (condition-case err
          (pcase op
            ('mapcar (mapcar #'identity arg))
            ('mapc (progn (mapc #'identity arg) arg))
            ('mapconcat (mapconcat (lambda (e) (format "%s" e)) arg ",")))
          (error (list 'error err)))
        arg)) (terpri))))
