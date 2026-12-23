;;; par-move-to-column.el --- Short ASCII column movement parity  -*- lexical-binding: t; -*-

(defun par-move-to-column-report (case-name column &optional force)
  (string-match "\\(m\\)" "match")
  (let ((result (condition-case err
                    (move-to-column column force)
                  (error err))))
    (prin1 (list case-name result (point) (buffer-string) (match-data t)))
    (terpri)))

(dolist (case '((one "ab\tc\n" 1 nil)
                (two "ab\tc\n" 2 nil)
                (long "ab\tc\n" 3 nil)
                (tab "a\tb\n" 2 nil)
                (force-tab "a\tb\n" 2 t)
                (newline "a\nb" 2 nil)
                (end "a" 2 nil)
                (force-end "a" 2 t)
                (multibyte "a漢z" 2 nil)
                (zero "abc\n" 0 nil)
                (invalid "abc\n" wrong nil)))
  (with-temp-buffer
    (let ((tab-width 8) (indent-tabs-mode nil))
      (insert (nth 1 case))
      (goto-char (point-min))
      (par-move-to-column-report (car case) (nth 2 case) (nth 3 case)))))

(with-temp-buffer
  (insert "xa\tb\n")
  (narrow-to-region 2 (point-max))
  (goto-char (point-min))
  (let ((tab-width 4))
    (par-move-to-column-report 'narrowed 2)))

(with-temp-buffer
  (insert "ab\n")
  (goto-char (point-min))
  (let ((table (make-display-table)))
    (aset table ?a [120 121])
    (setq buffer-display-table table)
    (par-move-to-column-report 'display-table 1)))

(with-temp-buffer
  (insert "abc\n")
  (goto-char (point-min))
  (let ((caller (byte-compile '(lambda () (move-to-column 2))))
        (original (symbol-function 'move-to-column))
        (wrapper (lambda (function &rest args)
                   (list 'advice (apply function args)))))
    (unwind-protect
        (progn
          (advice-add 'move-to-column :around wrapper)
          (prin1 (list (funcall caller) (point)))
          (terpri)
          (advice-remove 'move-to-column wrapper)
          (fset 'move-to-column (lambda (&rest args) (cons 'redefined args)))
          (prin1 (list (funcall caller) (point)))
          (terpri))
      (fset 'move-to-column original))))
