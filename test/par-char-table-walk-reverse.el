;;; par-char-table-walk-reverse.el --- Sparse walks and string copies -*- lexical-binding: t; -*-

(defun par-ct-walk (table &optional mutate)
  (let ((rows nil)
        (last-range nil)
        (borrowed t))
    (map-char-table
     (lambda (key value)
       (when (consp key)
         (when last-range (setq borrowed (and borrowed (eq key last-range))))
         (setq last-range key))
       (push (cons (if (consp key) (cons (car key) (cdr key)) key) value) rows)
       (when mutate (funcall mutate key value)))
     table)
    (list (nreverse rows) borrowed)))

(let* ((parent (make-char-table 'par-table 'parent-default))
       (table (make-char-table 'par-table nil)))
  (set-char-table-range parent '(4095 . 4097) 'parent-range)
  (set-char-table-parent table parent)
  (set-char-table-range table '(126 . 130) 'child)
  (set-char-table-range table '(65534 . 65537) 'child)
  (prin1 (par-ct-walk table))
  (terpri)
  (set-char-table-range table nil 'child-default)
  (prin1 (par-ct-walk table))
  (terpri))

(let ((table (make-char-table 'par-table nil)))
  (set-char-table-range table '(124 . 127) 'first)
  (set-char-table-range table 128 'second)
  (prin1 (par-ct-walk table
                       (lambda (_key value)
                         (when (eq value 'first)
                           (set-char-table-range table 129 'inserted)
                           (set-char-table-range table nil 'new-default)))))
  (terpri))

(let* ((table (make-char-table 'par-table nil))
       (original (and (fboundp 'emacs-char-table--raw-ref)
                      (symbol-function 'emacs-char-table--raw-ref)))
       (calls 0))
  (set-char-table-range table '(65 . 66) t)
  (unwind-protect
      (progn
        (when original
          (fset 'emacs-char-table--raw-ref
                (lambda (object index)
                  (when (eq object table) (setq calls (1+ calls)))
                  (funcall original object index))))
        (map-char-table #'ignore table))
    (when original (fset 'emacs-char-table--raw-ref original)))
  (prin1 (list 'sparse (< calls 32)))
  (terpri))

(dolist (input (list "" "abcdef" (string-to-multibyte "abc")
                     (unibyte-string 0 255 128)
                     (concat "Aλ" (string-as-multibyte (unibyte-string 255))
                             "日本😀" (string #x200000))
                     (propertize "aλ" 'face 'bold)))
  (let ((result (reverse input)))
    (prin1 (list (append result nil) (multibyte-string-p result)
                 (text-properties-at 0 result)))
    (terpri)))

(let ((original (symbol-function 'make-string))
      (calls 0))
  (unwind-protect
      (progn
        (fset 'make-string (lambda (&rest args)
                             (setq calls (1+ calls))
                             (apply original args)))
        (reverse "suffix")
        (reverse "日本語"))
    (fset 'make-string original))
  (prin1 (list 'allocation (zerop calls)))
  (terpri))

(let ((table (make-char-table 'par-table nil)))
  (set-char-table-range table nil 'default)
  (set-char-table-range table ?a 'ascii)
  (set-char-table-range table #x1000 'long)
  (set-char-table-range table #x200000 'multibyte)
  (dolist (range (list nil ?a #x1000 #x200000 '(97 . 99) '(2048 . 4096)))
    (prin1 (list range (char-table-range table range)))
    (terpri))
  (dolist (range (list 3 "range" '(65 . foo) '(foo . 65)))
    (condition-case err
        (progn (char-table-range table range) (princ "no-error
"))
      (error (prin1 (list (car err) (cdr err))) (terpri)))))
(condition-case err
    (progn (char-table-range nil ?a) (princ "no-error
"))
  (error (prin1 (list (car err) (cdr err))) (terpri)))
