;;; nelisp-mcu-avr-uart-test.el --- UART TX ring checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-mcu-aot)
(require 'nelisp-mcu-corpus-test)

(defconst nelisp-mcu-avr-uart-test--echo-corpus
  (expand-file-name "../peripheral-corpus/03-uart-echo.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun nelisp-mcu-avr-uart-test--echo-run (device)
  (let* ((dir (make-temp-file "mcu-uart-echo-" t))
         (default-directory (file-name-as-directory dir))
         (prefix (expand-file-name "echo" dir))
         (mcu (if (eq device 'uno) "atmega328p" "atmega2560"))
         (rx-vector (if (eq device 'uno) "18" "25"))
         (tx-vector (if (eq device 'uno) "19" "26")))
    (unwind-protect
        (progn
          (with-temp-file "input.vcd"
            (insert "$timescale 10ns $end\n$scope module logic $end\n$var wire 8 ! uar0_0 $end\n$upscope $end\n$enddefinitions $end\n#0\n#1000\nb01000001 !\n#5000\nb01000010 !\n#9000\nb00001010 !\n#50000\nb01111010 !\n"))
          (nelisp-mcu-aot-compile (nelisp-mcu-aot-read-file nelisp-mcu-avr-uart-test--echo-corpus) device prefix)
          (with-temp-buffer
            (let ((status (call-process "timeout" nil t nil "-s" "INT" "-k" "1s" "2s"
                                        "simavr" "-v" "-v" "-v" "-ti" rx-vector "-ti" tx-vector
                                        "-m" mcu "-f" "16000000" "-i" "input.vcd"
                                        (concat prefix ".hex"))))
              (unless (= status 0) (error "simavr UART run failed (%s): %s" status (buffer-string)))
              (unless (and (string-match-p "B\\." (buffer-string))
                           (string-match-p (format "IRQ%s calling" rx-vector) (buffer-string))
                           (string-match-p (format "IRQ%s calling" tx-vector) (buffer-string)))
                (error "UART echo or vector trace missing: %s" (buffer-string)))))
          t)
      (delete-directory dir t))))

(defun nelisp-mcu-avr-uart-test--tx-full-forms ()
  '((defun uart-unused-handler (source) nil)
    (nelisp-mcu-defirq uart0-rx uart-unused-handler)
    (nelisp-mcu-print (nelisp-mcu-uart-write 65))
    (let ((i 0))
      (while (< i 14)
        (nelisp-mcu-uart-write 65)
        (setq i (+ i 1))))
    (nelisp-mcu-print (nelisp-mcu-uart-write 65))
    (nelisp-mcu-done)))

(ert-deftest nelisp-mcu-avr-uart-tx-full-uno-mega ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (let* ((dir (make-temp-file "mcu-uart-full-" t))
           (prefix (expand-file-name "uart" dir))
           (artifact (nelisp-mcu-aot-compile
                   (nelisp-mcu-avr-uart-test--tx-full-forms) device prefix)))
      (unwind-protect
          (let ((transcript
                 (plist-get
                  (nelisp-mcu-corpus--parse-stats
                   (nelisp-mcu-corpus--simavr device (plist-get artifact :hex) 2))
                  :transcript)))
            (should (equal transcript "t\nnil\nMCU-DONE\n")))
        (delete-directory dir t)))))

(ert-deftest nelisp-mcu-avr-uart-echo-uno-mega ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega)) (should (nelisp-mcu-avr-uart-test--echo-run device))))

(provide 'nelisp-mcu-avr-uart-test)
;;; nelisp-mcu-avr-uart-test.el ends here
