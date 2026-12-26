;;; par-call-process-program.el --- errors for a program that cannot be run -*- lexical-binding: t; -*-

(dolist (p (list "." "/" "/tmp" "" "no-such-zz" "/etc/passwd" "./" "/no/such" ".."))
  (princ (format "%S %S\n" p (condition-case e (call-process p) (error e)))))
