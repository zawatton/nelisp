;;; nelisp-mcu-avr-irq-safety-test.el --- Bounded IRQ and atomic safety -*- lexical-binding: t; -*-
(require 'ert)
(require 'nelisp-mcu-aot)
(require 'nelisp-mcu-corpus-test)

(defun nelisp-mcu-avr-irq-safety-test--forms (atomic)
  (let ((long "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmn"))
    `((defun timer-handler (source) nil)
      (nelisp-mcu-defirq timer0-compa timer-handler)
      (nelisp-mcu-reg-write 'TCCR0A 2)
      (nelisp-mcu-reg-write 'OCR0A 249)
      (nelisp-mcu-reg-write 'TCCR0B 3)
      (nelisp-mcu-reg-bit-set 'TIMSK0 'OCIE0A)
      (nelisp-mcu-sei)
      ,(if atomic `(nelisp-mcu-atomic (nelisp-mcu-print ,long))
         `(nelisp-mcu-print ,long))
      (nelisp-mcu-cli)
      (nelisp-mcu-reg-write 'TCCR0B 0)
      (nelisp-mcu-print (nelisp-mcu-irq-overflow-p))
      (nelisp-mcu-print (nelisp-mcu-dispatch))
      (nelisp-mcu-print (nelisp-mcu-dispatch))
      (nelisp-mcu-done))))

(defun nelisp-mcu-avr-irq-safety-test--run (device atomic)
  (let* ((dir (make-temp-file "mcu-irq-safety-" t))
         (prefix (expand-file-name "irq" dir))
         (hex (concat prefix ".hex")))
    (unwind-protect
        (progn
          (nelisp-mcu-aot-compile (nelisp-mcu-avr-irq-safety-test--forms atomic) device prefix)
          (nelisp-mcu-corpus--parse-stats (nelisp-mcu-corpus--simavr device hex 2)))
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-avr-irq-safety-atomic-and-overflow ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (let ((atomic (plist-get (nelisp-mcu-avr-irq-safety-test--run device t) :transcript))
          (overflow (plist-get (nelisp-mcu-avr-irq-safety-test--run device nil) :transcript)))
      (should (equal atomic "\"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmn\"\nnil\n0\n0\nMCU-DONE\n"))
      (should (equal overflow "\"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmn\"\nt\n15\n0\nMCU-DONE\n")))))

(provide 'nelisp-mcu-avr-irq-safety-test)
;;; nelisp-mcu-avr-irq-safety-test.el ends here
