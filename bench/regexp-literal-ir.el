;;; regexp-literal-ir.el --- Byte-compiled literal regexp Ir workload -*- lexical-binding: t; -*-

;; Compile this file with GNU 31.1 and load the resulting .elc on both engines.
;; Restore and reinitialize the NeLisp runtime dump before loading the driver.
;; Measure both arms with equal COUNTS and subtract the control instructions.

(defun regexp-literal-ir-run (count control start stop)
  (let ((x-s "foo bar baz")
        (case-fold-search t)
        (gc-cons-threshold most-positive-fixnum)
        (gc-cons-percentage 1.0)
        result)
    (unless (byte-code-function-p (symbol-function 'regexp-literal-ir-run))
      (error "Load the byte-compiled literal regexp benchmark"))
    (garbage-collect)
    (string-match "bar" x-s)
    (funcall start)
    (if control
        (dotimes (_ count) (setq result x-s))
      (dotimes (_ count) (setq result (string-match "bar" x-s))))
    (funcall stop)
    (unless (equal result (if control x-s 4))
      (error "Unexpected literal regexp result: %S" result))
    (princ "IR-DONE\n")))
