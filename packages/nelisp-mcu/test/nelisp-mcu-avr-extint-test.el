;;; nelisp-mcu-avr-extint-test.el --- External IRQ simulator checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-mcu-aot)
(require 'nelisp-mcu-simavr-test)

(defun nelisp-mcu-avr-extint-test--forms (source marker)
  (append
   `((defun extint-handler (event)
       (nelisp-mcu-print ,marker))
     (nelisp-mcu-defirq ,source extint-handler)
     (nelisp-mcu-reg-write 'EICRA 3)
     (nelisp-mcu-reg-write 'EIMSK 1))
   (when (eq source 'pcint0)
     '((nelisp-mcu-reg-write 'PCMSK0 1)
       (nelisp-mcu-reg-write 'PCICR 1)))
   '((nelisp-mcu-sei)
     (while t (nelisp-mcu-dispatch)))))

(defun nelisp-mcu-avr-extint-test--run (device source)
  (let* ((dir (make-temp-file "mcu-extint-run-" t))
         (default-directory (file-name-as-directory dir))
         (prefix (expand-file-name "extint" dir))
         (mcu (if (eq device 'uno) "atmega328p" "atmega2560"))
         (signal (cond ((eq source 'pcint0) "iogB_0")
                       ((eq device 'uno) "iogD_2")
                       (t "iogD_0")))
         (vcd (expand-file-name "input.vcd" dir))
         (marker (if (eq source 'int0) "int0-hit" "pcint0-hit")))
    (unwind-protect
        (progn
          (with-temp-file vcd
            (insert (format "$timescale 10ns $end\n$scope module logic $end\n$var wire 1 ! %s $end\n$upscope $end\n$enddefinitions $end\n#0\n#1000\n0!\n#5000\n1!\n#9000\n0!\n#50000\n1!\n" signal)))
          (nelisp-mcu-aot-compile
           (nelisp-mcu-avr-extint-test--forms source marker) device prefix)
          (with-temp-buffer
            (let ((status (call-process "timeout" nil t nil "-s" "INT" "-k" "1s" "2s"
                                        "simavr" "-m" mcu "-f" "16000000"
                                        "-i" "input.vcd" (concat prefix ".hex"))))
              (unless (= status 0)
                (error "simavr VCD run failed (%s): %s" status (buffer-string)))
              (unless (string-match-p (regexp-quote marker) (buffer-string))
                (error "simavr delivered no %s IRQ marker: %s" source (buffer-string)))))
          t)
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-avr-extint-compiles-uno-and-mega ()
  (dolist (device '(uno mega))
    (dolist (source '(int0 pcint0))
      (let* ((dir (make-temp-file "mcu-extint-" t))
             (prefix (expand-file-name "extint" dir)))
        (unwind-protect
            (should (plist-get (nelisp-mcu-aot-compile
                                (nelisp-mcu-avr-extint-test--forms
                                 source (if (eq source 'int0) "int0-hit" "pcint0-hit"))
                                device prefix)
                               :hex))
          (delete-directory dir t))))))

(ert-deftest nelisp-mcu-avr-extint-vcd-uno-mega ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (dolist (source '(int0 pcint0))
      (should (nelisp-mcu-avr-extint-test--run device source)))))

(provide 'nelisp-mcu-avr-extint-test)
;;; nelisp-mcu-avr-extint-test.el ends here
