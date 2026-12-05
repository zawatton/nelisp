;;; par-native-row-primitives.el --- Native primitive results and errors -*- lexical-binding: t; -*-

(defun native-row-primitives-report (case thunk)
  (let ((print-circle t))
    (prin1 (list case (condition-case data
                          (funcall thunk)
                        (error data))))
    (terpri)))

(let ((values (list nil t 8 'a '(a . b) "abc" [a] (record 'row-record 'slot))))
  (native-row-primitives-report
   'predicates
   (lambda ()
     (mapcar (lambda (value)
               (list (recordp value) (consp value) (vectorp value)
                     (stringp value) (symbolp value) (null value)
                     (eq value 'a)))
             values))))

(let ((record (record 'row-record 'slot))
      (vector (vector 'slot))
      (pair (cons 'a 'b)))
  (native-row-primitives-report 'record (lambda () (list (aref record 0) (aref record 1))))
  (native-row-primitives-report 'store (lambda ()
                                        (list (aset record 1 'r) (aref record 1)
                                              (aset vector 0 'v) (aref vector 0)
                                              (setcar pair 'c) (setcdr pair 'd)
                                              (car pair) (cdr pair))))
  (native-row-primitives-report 'lengths (lambda () (list (length '(a b)) (length vector)
                                                         (length "aλ") (length nil))))
  (native-row-primitives-report 'record-bounds (lambda () (aref record 2)))
  (native-row-primitives-report 'vector-bounds (lambda () (aref vector -1)))
  (native-row-primitives-report 'store-bounds (lambda () (aset vector 1 t))))

(defvar native-row-primitives-length
  (if (fboundp 'nelisp-nc-select)
      (progn
        (load (expand-file-name "nelisp-nc3-fx.el"
                                (file-name-directory load-file-name))
              nil t t)
        (nelisp--fx-register 'nc3-length)
        (unless (nelisp-nc-select 'nc3-length 'native)
          (error "Missing native length row"))
        #'nc3-length)
    #'length))

(let ((non-cons 17)
      (non-array '(a))
      (non-index 'bad-index)
      (dotted (cons 'a 'b))
      (circular (list 'a))
      (quoted-car '(a b))
      (quoted-cdr '(c d)))
  (setcdr circular circular)
  (native-row-primitives-report 'car-type (lambda () (car non-cons)))
  (native-row-primitives-report 'cdr-type (lambda () (cdr non-cons)))
  (native-row-primitives-report 'setcar-type (lambda () (setcar non-cons t)))
  (native-row-primitives-report 'setcdr-type (lambda () (setcdr non-cons t)))
  (native-row-primitives-report 'setcar-quoted (lambda () (setcar quoted-car t)))
  (native-row-primitives-report 'setcdr-quoted (lambda () (setcdr quoted-cdr t)))
  (native-row-primitives-report 'aref-array (lambda () (aref non-array 0)))
  (native-row-primitives-report 'aset-array (lambda () (aset non-array 0 t)))
  (native-row-primitives-report 'aref-index (lambda () (aref [a] non-index)))
  (native-row-primitives-report 'aset-index (lambda () (aset [a] non-index t)))
  (native-row-primitives-report 'length-type (lambda () (funcall native-row-primitives-length non-cons)))
  (native-row-primitives-report 'length-dotted (lambda () (funcall native-row-primitives-length dotted)))
  (native-row-primitives-report 'length-circular (lambda () (funcall native-row-primitives-length circular))))

;; These helpers have baked FXIR rows. On GNU use their array operations
;; directly so the test also covers failures leaving a native row.
(let ((type (if (fboundp 'nelisp--record-type) 'nelisp--record-type
              (lambda (object) (aref object 0))))
      (store (if (fboundp 'nelisp--record-set) 'nelisp--record-set
               (lambda (object index value) (aset object (1+ index) value)))))
  (native-row-primitives-report 'row-type
                                (lambda () (funcall type (record 'row-record 'slot))))
  (native-row-primitives-report 'row-type-error (lambda () (funcall type 17)))
  (native-row-primitives-report 'row-type-bounds (lambda () (funcall type [])))
  (native-row-primitives-report 'row-store-bounds
                                (lambda () (funcall store (record 'row-record 'slot) 1 t))))

;; GNU exposes these operations as aref/aset. The raw NeLisp entries use the
;; same checked array semantics and bypass only its Lisp char-table adapter.
(let ((raw-aref (if (fboundp 'nelisp--raw-aref) 'nelisp--raw-aref 'aref))
      (raw-aset (if (fboundp 'nelisp--raw-aset) 'nelisp--raw-aset 'aset))
      (record (record 'row-record 'old))
      (vector (vector 'old)))
  (native-row-primitives-report 'raw-record
                                (lambda () (list (funcall raw-aref record 0)
                                                 (funcall raw-aset record 1 'new)
                                                 (funcall raw-aref record 1))))
  (native-row-primitives-report 'raw-vector
                                (lambda () (list (funcall raw-aset vector 0 'new)
                                                 (funcall raw-aref vector 0))))
  (native-row-primitives-report 'raw-array-type (lambda () (funcall raw-aref 'old 0)))
  (native-row-primitives-report 'raw-index-type (lambda () (funcall raw-aset vector 'index t)))
  (native-row-primitives-report 'raw-bounds (lambda () (funcall raw-aref vector 1))))

;;; par-native-row-primitives.el ends here
