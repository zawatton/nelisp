;;; par-word-strictly.el --- GNU word motion ignoring boundary tables -*- lexical-binding: t; -*-

(dolist (name '(forward-word-strictly backward-word-strictly))
  (let ((file (symbol-file name 'defun)))
    (princ (format "%S owner=%S\n" name
                   (and file (file-name-base file))))))
(with-temp-buffer
  (insert "one two, three_four 五六 seven\n")
  (goto-char (point-min))
  (dolist (arg '(nil 1 2 -1 10 -10))
    (let ((value (forward-word-strictly arg)))
      (princ (format "forward %S -> %S %S\n" arg value (point)))))
  (goto-char (point-max))
  (dolist (arg '(nil 1 2 -1 10 -10))
    (let ((value (backward-word-strictly arg)))
      (princ (format "backward %S -> %S %S\n" arg value (point))))))
;; A boundary table that `forward-word' honors is ignored by the strict forms.
(with-temp-buffer
  (insert "alpha beta")
  (let ((find-word-boundary-function-table (make-char-table nil)))
    (set-char-table-range find-word-boundary-function-table t
                          (lambda (pos _limit) (1+ pos)))
    (goto-char (point-min))
    (forward-word-strictly)
    (princ (format "table forward %S\n" (point)))
    (goto-char (point-max))
    (backward-word-strictly)
    (princ (format "table backward %S\n" (point)))))
(princ (format "empty table %S\n" (char-table-p word-move-empty-char-table)))
