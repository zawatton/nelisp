;;; par-ct-topology.el --- Char-table topology parity -*- lexical-binding: t; -*-

(let ((parent (make-char-table 'par-ct-topology))
      (table (make-char-table 'par-ct-topology)))
  (set-char-table-range parent '(#x4e00 . #x4e81) 'parent)
  (set-char-table-parent table parent)
  (set-char-table-range table '(#x4e00 . #x4e80) 'local)
  (aset table #x4e01 nil)
  (aset table #x4e02 'written)
  (set-char-table-range table #x4e03 'range-written)
  (prin1 (list 'split
               (mapcar (lambda (char) (aref table char))
                       '(#x4dff #x4e00 #x4e01 #x4e02 #x4e03 #x4e7f #x4e80 #x4e81 #x4e82))))
  (terpri)
  (prin1 (list 'local-cons-range
               (char-table-range table #x4e01)
               (char-table-range table '(#x4e01 . #x4e02))
               (progn
                 (set-char-table-range table nil 'fallback)
                 (char-table-range table '(#x4e01 . #x4e02)))))
  (terpri))

(let ((purpose 'par-ct-topology-extras))
  (put purpose 'char-table-extra-slots 2)
  (let ((table (make-char-table purpose 'initial)))
    (put purpose 'char-table-extra-slots 0)
    (prin1 (list 'extra-init
                 (char-table-extra-slot table 0)
                 (set-char-table-extra-slot table 0 'changed)
                 (char-table-extra-slot table 0)
                 (char-table-extra-slot table 1)))
    (terpri)))

(let ((table (make-char-table 'par-ct-topology)) seen)
  (aset table #x4e00 'first)
  (aset table #x4e01 'second)
  (aset table #x4e05 'last)
  (map-char-table
   (lambda (key value)
     (push (cons (if (consp key) (cons (car key) (cdr key)) key) value) seen)
     (when (eq value 'first)
       (aset table #x4e03 'inserted)))
   table)
  (prin1 (cons 'live-map (nreverse seen)))
  (terpri))

(let ((table (make-char-table 'par-ct-topology-no-extras)))
  (prin1 (list 'undeclared-extra
               (condition-case err
                   (char-table-extra-slot table 0)
                 (args-out-of-range (car err)))))
  (terpri))

(let* ((raw (concat "#^[nil nil par-ct-topology ascii root "
                    (mapconcat #'identity (make-list 63 "nil") " ") "]"))
       (read-circle nil)
       (table (car (read-from-string raw)))
       (copy (copy-sequence table)))
  (prin1 (list 'detached-ascii
               (aref table 0)
               (aref table 128)
               (char-table-range table '(0 . 1))
               (aref copy 0)
               (equal table copy)))
  (terpri))
