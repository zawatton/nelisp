;;; ir-syntax-class-row.el --- Syntax and regexp character lookup -*- lexical-binding: t; -*-

(defun selfgate-syntax-class (n)
  "Measure the syntax table and POSIX character lookup paths."
  (with-temp-buffer
    (insert "a ")
    (let ((table (syntax-table))
          (text (buffer-string))
          word space posix)
      (nelisp--syntax-class-at table text 1)
      (nlre--posix-class-p "alpha" ?a)
      (pcf-ir-request 0)
      (dotimes (_ n)
        (setq word (nelisp--syntax-class-at table text 1)
              space (nelisp--syntax-class-at table text 2)
              posix (nlre--posix-class-p "alpha" ?a)))
      (pcf-ir-request 1)
      (when (> n 0)
        (unless (and (eq word ?w) (eq space ?\s) posix)
          (error "Unexpected syntax or POSIX class: %S %S %S" word space posix)))))
  (princ "IR-ROW-COMPLETE\n"))
