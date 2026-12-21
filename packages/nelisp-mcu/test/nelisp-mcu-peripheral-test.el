;;; nelisp-mcu-peripheral-test.el --- Peripheral simulator checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'nelisp-mcu-aot)
(require 'nelisp-mcu-simavr-test)
(require 'nelisp-mcu-corpus-test)

(defconst nelisp-mcu-peripheral-test--corpus
  (expand-file-name "../peripheral-corpus/01-timer-blink.el"
                    (file-name-directory (or load-file-name buffer-file-name))))
(defconst nelisp-mcu-peripheral-test--adc-corpus
  (expand-file-name "../peripheral-corpus/04-adc-uart.el"
                    (file-name-directory (or load-file-name buffer-file-name))))
(defconst nelisp-mcu-peripheral-test--tick-corpus
  (expand-file-name "../peripheral-corpus/05-tick-count.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun nelisp-mcu-peripheral-test--timer-blink (device)
  (let* ((dir (make-temp-file "mcu-timer-" t))
         (default-directory (file-name-as-directory dir))
         (vcd (expand-file-name "timer.vcd" dir))
         (prefix (expand-file-name "timer" dir))
         (mcu (if (eq device 'uno) "atmega328p" "atmega2560")))
    (unwind-protect
        (progn
          (nelisp-mcu-simavr--carrier "timer.vcd" mcu (if (eq device 'uno) 5 7))
          (let ((image (nelisp-mcu-aot-compile
                        (nelisp-mcu-aot-read-file nelisp-mcu-peripheral-test--corpus)
                        device prefix)))
            (with-temp-buffer
              (let ((status (call-process "timeout" nil t nil "-s" "INT" "-k" "1s" "1s"
                                          "simavr" "-m" mcu "-f" "16000000"
                                          "timer.vcd.elf" "-ff" (concat prefix ".hex"))))
                (unless (memq status '(0 124 130))
                  (error "simavr failed (%s): %s" status (buffer-string)))))
            (let ((edges (nelisp-mcu-simavr--edges vcd (if (eq device 'uno) "PB5" "PB7"))))
              (should (> (length edges) 5))
              (dolist (pair (cl-loop for (a b) on edges while b collect (cons a b)))
                (let ((dt (- (cdr pair) (car pair))))
                  (should (<= (* 0.98 16384000) dt (* 1.02 16384000)))))
              (list :device device :manifest image :edges edges))))
      (delete-directory dir t))))

(defun nelisp-mcu-peripheral-test--pwm-forms (register)
  `((nelisp-mcu-reg-bit-set 'PWM-DDR 'PWM-BIT)
    (nelisp-mcu-reg-write 'TCCR0A 131)
    (nelisp-mcu-reg-write ',register 63)
    (nelisp-mcu-reg-write 'TCCR0B 2)
    (while t nil)))

(defun nelisp-mcu-peripheral-test--pwm (device register)
  (let* ((dir (make-temp-file "mcu-pwm-" t))
         (default-directory (file-name-as-directory dir))
         (vcd (expand-file-name "pwm.vcd" dir))
         (prefix (expand-file-name "pwm" dir))
         (pin (if (eq device 'uno) 6 7))
         (port (if (eq device 'uno) "D" "B"))
         (signal (format "P%s%d" port pin))
         (mcu (if (eq device 'uno) "atmega328p" "atmega2560")))
    (unwind-protect
        (progn
          (nelisp-mcu-simavr--carrier "pwm.vcd" mcu pin port)
          (nelisp-mcu-aot-compile (nelisp-mcu-peripheral-test--pwm-forms register)
                                  device prefix)
          (with-temp-buffer
            (let ((status (call-process "timeout" nil t nil "-s" "INT" "-k" "1s" "1s"
                                        "simavr" "-m" mcu "-f" "16000000"
                                        "pwm.vcd.elf" "-ff" (concat prefix ".hex"))))
              (unless (memq status '(0 124 130))
                (error "simavr PWM failed (%s): %s" status (buffer-string)))))
          (let ((edges (nelisp-mcu-simavr--edges vcd signal t)))
            (should (>= (length edges) 7))
            (let ((steady (nthcdr 2 edges)))
              (dolist (pair (cl-loop for (a b) on steady while b collect (cons a b)))
                (let ((width (- (car (cdr pair)) (car (car pair)))))
                  (if (= (cdr (car pair)) 1)
                      (should (<= (* 0.98 32000) width (* 1.02 32000)))
                    (should (<= (* 0.98 96000) width (* 1.02 96000)))))))
            edges))
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-peripheral-timer-blink-uno ()
  (skip-unless (executable-find "simavr"))
  (nelisp-mcu-peripheral-test--timer-blink 'uno))
(ert-deftest nelisp-mcu-peripheral-timer-blink-mega ()
  (skip-unless (executable-find "simavr"))
  (nelisp-mcu-peripheral-test--timer-blink 'mega))
(ert-deftest nelisp-mcu-peripheral-pwm-uno ()
  (skip-unless (executable-find "simavr"))
  (nelisp-mcu-peripheral-test--pwm 'uno 'OCR0A))
(ert-deftest nelisp-mcu-peripheral-pwm-mega ()
  (skip-unless (executable-find "simavr"))
  (nelisp-mcu-peripheral-test--pwm 'mega 'OCR0A))
(ert-deftest nelisp-mcu-peripheral-pwm-wrong-compare-register ()
  (skip-unless (executable-find "simavr"))
  (should-error (nelisp-mcu-peripheral-test--pwm 'uno 'OCR0B) :type 'ert-test-failed))
(ert-deftest nelisp-mcu-peripheral-adc-default-uno ()
  (skip-unless (executable-find "simavr"))
  (should (equal (plist-get (nelisp-mcu-corpus--compile-run
                             nelisp-mcu-peripheral-test--adc-corpus 'uno) :transcript)
                 "0\n0\ndone\nMCU-DONE\n")))
(ert-deftest nelisp-mcu-peripheral-adc-default-mega ()
  (skip-unless (executable-find "simavr"))
  (should (equal (plist-get (nelisp-mcu-corpus--compile-run
                             nelisp-mcu-peripheral-test--adc-corpus 'mega) :transcript)
                 "0\n0\ndone\nMCU-DONE\n")))
(ert-deftest nelisp-mcu-peripheral-tick-count-both-devices ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (should (equal (plist-get (nelisp-mcu-corpus--compile-run
                               nelisp-mcu-peripheral-test--tick-corpus device) :transcript)
                   "4\n8\n12\n16\nMCU-DONE\n"))))

(provide 'nelisp-mcu-peripheral-test)
;;; nelisp-mcu-peripheral-test.el ends here
