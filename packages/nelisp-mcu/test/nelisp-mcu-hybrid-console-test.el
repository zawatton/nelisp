;;; nelisp-mcu-hybrid-console-test.el --- hybrid UART console checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'nelisp-mcu-aot)
(require 'nelisp-mcu-simavr-test)
(require 'nelisp-mcu-corpus-test)

(defconst nelisp-mcu-hybrid-test--sample
  (expand-file-name "../peripheral-corpus/06-hybrid-console.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun nelisp-mcu-hybrid-test--input-vcd (file lines &optional first-tick)
  "Write simavr's UART0 RX VCD fixture to FILE for LINES."
  (with-temp-file file
    (insert "$timescale 10ns $end\n$scope module logic $end\n"
            "$var wire 8 ! uar0_0 $end\n$upscope $end\n"
            "$enddefinitions $end\n#0\n")
    (let ((tick (or first-tick 1000000)))
      (insert (format "#%d\nb00001010 !\n" tick))
      (setq tick (+ tick 2220000))
      (dolist (line lines)
        (dolist (byte (append (string-to-list line) '(10)))
          (insert (format "#%d\nb%s !\n" tick
                          (mapconcat (lambda (bit) (if (/= 0 (logand byte (ash 1 bit))) "1" "0"))
                                     '(7 6 5 4 3 2 1 0) "")))
          (setq tick (+ tick 120000)))
        (setq tick (+ tick 2100000)))
      (insert (format "#%d\nb00100000 !\n#%d\nb00100000 !\n"
                      tick (+ tick 3000000))))))

(defun nelisp-mcu-hybrid-test--transcript (raw)
  "Extract all green UART records from simavr RAW output."
  (let ((pattern (concat "\e\\[32m\\([^\n]*\\)\\.\n\e\\[0m"))
        (start 0) records)
    (while (string-match pattern raw start)
      (push (match-string 1 raw) records)
      (setq start (match-end 0)))
    (concat (mapconcat #'identity (nreverse records) "\n") "\n")))

(defun nelisp-mcu-hybrid-test--run (device lines &optional trace extra-forms)
  (let* ((dir (make-temp-file "mcu-a4-" t))
         (default-directory (file-name-as-directory dir))
         (prefix (expand-file-name "console" dir))
         (vcd (expand-file-name "edges.vcd" dir))
         (mcu (if (eq device 'uno) "atmega328p" "atmega2560")))
    (unwind-protect
        (progn
          (nelisp-mcu-hybrid-test--input-vcd "input.vcd" lines
                                             (if trace 5000000 1000000))
          (when trace
            (nelisp-mcu-simavr--carrier "edges.vcd" mcu (if (eq device 'uno) 5 7)))
          (nelisp-mcu-aot-compile
           (append (nelisp-mcu-aot-read-file nelisp-mcu-hybrid-test--sample)
                   extra-forms)
           device prefix)
          (with-temp-buffer
            (let ((status (apply #'call-process "timeout" nil t nil
                                 (append (list "-s" "INT" "-k" "1s" "5s"
                                               "simavr" "-m" mcu "-f" "16000000"
                                               "-i" "input.vcd")
                                         (when trace (list "edges.vcd.elf" "-ff"))
                                         (list (concat prefix ".hex"))))))
              (unless (memq status '(0 124 130))
                (error "simavr console run failed (%s): %s" status (buffer-string)))
              (let ((transcript (nelisp-mcu-hybrid-test--transcript (buffer-string))))
                (if trace (list transcript (nelisp-mcu-simavr--edges vcd (if (eq device 'uno) "PB5" "PB7"))) transcript)))))
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-hybrid-session-and-recovery ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (let ((out (nelisp-mcu-hybrid-test--run
                device '("(+ 1 2)" "(missing-function)" "(car 3)"
                         "(defun led-on () nil)" "(if t 4 5)"))))
      (should (equal out
                     "> \n3\n> \nMCU-ERROR void-function\n> \nMCU-ERROR wrong-type-argument\n> \nMCU-ERROR nelisp-mcu-frozen\n> \n4\n> \n")))))

(ert-deftest nelisp-mcu-hybrid-bounded-reader-errors ()
  (skip-unless (executable-find "simavr"))
  (let ((long (concat "(" (make-string 100 ?a) ")")))
    (dolist (device '(uno mega))
      (let ((out (nelisp-mcu-hybrid-test--run device (list "(" long "(+ 2 3)"))))
        (should (equal out
                       "> \nMCU-ERROR invalid-read-syntax\n> \nMCU-ERROR nelisp-mcu-line-too-long\n> \n5\n> \n"))))))

(ert-deftest nelisp-mcu-hybrid-device-capacity-is-in-budget ()
  (let ((dir (make-temp-file "mcu-hybrid-capacity-" t)))
    (unwind-protect
        (dolist (device '(uno mega))
          (let* ((artifact (nelisp-mcu-aot-compile
                            (nelisp-mcu-aot-read-file nelisp-mcu-hybrid-test--sample)
                            device (expand-file-name (format "%s-console" device) dir)))
                 (flash (plist-get artifact :flash-bytes))
                 (sram (plist-get artifact :sram-bytes))
                 (profile (nelisp-mcu-avr-device device)))
            (should (> flash 0))
            (should (<= flash (- (plist-get profile :flash) (plist-get profile :boot-reserve))))
            (should (> sram 0))
            (should (<= sram (+ 1 (- (plist-get profile :ramend) (plist-get profile :sram-start)))))))
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-hybrid-supported-forms-match-gnu ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (dolist (file '("01-arithmetic.el" "02-bindings.el" "04-setq.el"
                  "05-branches.el" "14-length-nth.el" "19-overflow-endpoints.el"
                  "22-strings-symbols.el"))
    (let* ((forms (nelisp-mcu-corpus--forms
                   (expand-file-name file nelisp-mcu-corpus-directory)))
           (exprs (mapcar #'nelisp-mcu-hybrid-test--strip-print
                          (cl-remove-if (lambda (form)
                                          (eq (car-safe form) 'nelisp-mcu-done))
                                        forms)))
           (host-file (make-temp-file "mcu-a4-golden-" nil ".el"))
           (host nil))
      (unwind-protect
          (progn
            (with-temp-file host-file
              (insert ";;; -*- lexical-binding: t; -*-\n")
              (dolist (expr exprs)
                (insert (format "(nelisp-mcu-print %S)\n" expr)))
              (insert "(nelisp-mcu-done)\n"))
            (setq host (nelisp-mcu-corpus--host host-file))
            (let ((expected (concat "> \n"
                                    (mapconcat #'identity
                                               (butlast (split-string host "\n" t))
                                               "\n> \n")
                                    "\n> \n"))
                  (out (nelisp-mcu-hybrid-test--run
                           device (mapcar #'prin1-to-string exprs))))
              (should (equal out expected))))
        (delete-file host-file))))))

(defun nelisp-mcu-hybrid-test--strip-print (form)
  (cond ((and (consp form) (eq (car form) 'nelisp-mcu-print))
         (nelisp-mcu-hybrid-test--strip-print (cadr form)))
        ((and (consp form) (eq (car form) 'quote)) form)
        ((consp form) (mapcar #'nelisp-mcu-hybrid-test--strip-print form))
        (t form)))

(ert-deftest nelisp-mcu-hybrid-blink-interval-changes-on-vcd ()
  (skip-unless (executable-find "simavr"))
  (dolist (device '(uno mega))
    (let* ((result (nelisp-mcu-hybrid-test--run
                  device '("(set-blink-interval 2)") t))
         (edges (cadr result)) (before (cl-subseq edges 1 4))
         (after (last edges 4)))
      (should (>= (length edges) 8))
      (should (equal (car result) "> \n2\n> \n"))
      (dolist (pair (cl-loop for (a b) on before while b collect (cons a b)))
        (should (<= (* 0.98 65536000) (- (cdr pair) (car pair)) (* 1.02 65536000))))
      (dolist (pair (cl-loop for (a b) on after while b collect (cons a b)))
        (should (<= (* 0.98 32768000) (- (cdr pair) (car pair)) (* 1.02 32768000)))))))

(ert-deftest nelisp-mcu-hybrid-negative-number-reader-regression ()
  (skip-unless (executable-find "simavr"))
  (should
   (equal (nelisp-mcu-hybrid-test--run 'mega '("-7" "-8192" "(- 4 6)"))
          "> \n-7\n> \n-8192\n> \n-2\n> \n")))

(ert-deftest nelisp-mcu-hybrid-persistent-symbol-state ()
  (skip-unless (executable-find "simavr"))
  (should
   (equal (nelisp-mcu-hybrid-test--run
           'mega '("(setq saved (list \"hi\" 'token))"
                   "saved" "(let ((saved 1)) (setq saved 2) saved)"))
          "> \n(\"hi\" token)\n> \n(\"hi\" token)\n> \n2\n> \n")))

(ert-deftest nelisp-mcu-hybrid-shared-gc-preserves-console-roots ()
  (skip-unless (executable-find "simavr"))
  (let* ((extra '((defun console-metrics ()
                    (let ((i 0) (scratch nil))
                      (while (< i 180)
                        (setq scratch (cons i nil) i (+ i 1))))
                  (nelisp-mcu-done)
                  nil)
                 (nelisp-mcu-publish console-metrics)))
         (out (nelisp-mcu-hybrid-test--run
               'mega '("(setq saved (list \"hi\" 'token))"
                       "(console-metrics)" "saved") nil extra)))
    (should (string-match "MCU-STATS \\([0-9A-F]\\{4\\}\\) \\([0-9A-F]\\{4\\}\\) \\([0-9A-F]\\{4\\}\\)\n" out))
    (let ((stack (string-to-number (match-string 1 out) 16))
          (count (string-to-number (match-string 2 out) 16)))
      (should (> count 0))
      (should (< stack 384)))
    (should
     (equal (replace-regexp-in-string
             "MCU-STATS [0-9A-F]\\{4\\} [0-9A-F]\\{4\\} [0-9A-F]\\{4\\}"
             "MCU-STATS" out)
            "> \n(\"hi\" token)\n> \nMCU-STATS\nMCU-DONE\nnil\n> \n(\"hi\" token)\n> \n"))))

(provide 'nelisp-mcu-hybrid-console-test)
;;; nelisp-mcu-hybrid-console-test.el ends here
