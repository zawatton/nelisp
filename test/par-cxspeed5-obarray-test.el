;;; -*- lexical-binding: t; -*-
(defun cxspeed5-obarray-capture (table string &optional predicate)
  (condition-case err
      (test-completion string table predicate)
    (error (list 'error err))))
(dolist (size '(100 20000))
  (let ((table (make-vector size 0)))
    (dotimes (i size)
      (intern (format "item-%05d" i) table))
    (intern "字-001" table)
    (intern "字-002" table)
    (prin1 (list size
                 (cxspeed5-obarray-capture table "item-00000")
                 (cxspeed5-obarray-capture table (if (= size 100) "item-00099" "item-19999"))
                 (cxspeed5-obarray-capture table "字-001")
                 (cxspeed5-obarray-capture table "missing")
                 (let ((completion-ignore-case t))
                   (cxspeed5-obarray-capture table "ITEM-00005"))
                 (cxspeed5-obarray-capture
                  table "item-00005"
                  (lambda (symbol) (string= (symbol-name symbol) "item-00005")))
                 (let ((completion-regexp-list '("005\\\\'")))
                   (cxspeed5-obarray-capture table "item-00005"))
                 (let ((completion-regexp-list '("004\\\\'")))
                   (cxspeed5-obarray-capture table "item-00005"))
                 (cxspeed5-obarray-capture
                  table "item-00005" (lambda (&rest _) (error "obarray-predicate")))
                 (cxspeed5-obarray-capture (make-vector 3 nil) "x")
                 (cxspeed5-obarray-capture table 7)))
    (terpri)))
