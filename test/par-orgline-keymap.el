;;; par-orgline-keymap.el --- Char-table mapping parity -*- lexical-binding: t; -*-

(defalias 'par-orgline-make-char-table
  (if (fboundp 'nelisp--chartab-make-char-table)
      #'nelisp--chartab-make-char-table
    #'make-char-table))

(defun par-orgline-runs (table)
  (let (runs last-range (same-range t))
    (map-char-table (lambda (key value)
                      (when (consp key)
                        (when last-range (setq same-range (and same-range (eq key last-range))))
                        (setq last-range key))
                      (push (list (if (consp key) (cons (car key) (cdr key)) key)
                                  value)
                            runs))
                    table)
    (list (nreverse runs) same-range)))

(with-temp-buffer
  (let* ((table (par-orgline-make-char-table 'keymap))
         (parent (par-orgline-make-char-table 'keymap))
         (grandparent (par-orgline-make-char-table 'keymap)))
    (set-char-table-range grandparent '(120 . 132) 'grandparent)
    (set-char-table-range parent '(125 . 145) 'parent)
    (set-char-table-parent parent grandparent)
    (set-char-table-parent table parent)
    (set-char-table-range table 0 'zero)
    (set-char-table-range table '(126 . 129) 'cross-ascii)
    (set-char-table-range table 145 'parent)
    (set-char-table-range table '(4093 . 4099) 'cross-subtable)
    (set-char-table-range table '(65534 . 65539) 'cross-top)
    (set-char-table-range table #x3fffff 'last)
    (princ (format "%S\n" (par-orgline-runs table)))
    (set-char-table-range table nil 'default)
    (princ (format "%S\n" (par-orgline-runs table)))))

(let ((table (par-orgline-make-char-table 'keymap)) runs)
  (set-char-table-range table '(0 . 2) 'first)
  (set-char-table-range table 5 'second)
  (map-char-table
   (lambda (key value)
     (push (list (if (consp key) (cons (car key) (cdr key)) key) value) runs)
     (when (eq value 'first)
       (set-char-table-range table '(9 . 11) 'added)
       (set-char-table-range table nil 'subsequent-default)))
   table)
  (princ (format "%S\n" (nreverse runs))))

(let ((keymap (make-keymap)) (prefix (make-sparse-keymap)))
  (define-key keymap [97] 'before)
  (define-key keymap [955] 'before)
  (define-key keymap [113] prefix)
  (define-key prefix [98] 'before)
  (substitute-key-definition 'before 'after keymap)
  (princ (format "%S\n"
                 (mapcar (lambda (key) (lookup-key keymap key))
                         '([97] [955] [113 98] [99])))))

(let ((table (par-orgline-make-char-table 'keymap)))
  (set-char-table-range table nil 'default)
  (set-char-table-range table '(#x3f0000 . #x3fffff) 'last-block)
  (princ (format "%S\n" (par-orgline-runs table))))
