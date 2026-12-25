;;; nelisp-mcu-corpus-test.el --- A2 differential corpus -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'nelisp-mcu-avr-asm)
(require 'nelisp-mcu-host-shim)

(defconst nelisp-mcu-corpus-directory
  (expand-file-name "../corpus" (file-name-directory (or load-file-name buffer-file-name))))
(defconst nelisp-mcu-corpus-test-directory
  (file-name-directory (or load-file-name buffer-file-name)))
(defvar nelisp-mcu-corpus-artifact-directory nil)
(defconst nelisp-mcu-corpus-files
  (sort (directory-files nelisp-mcu-corpus-directory t "^[0-9].*\\.el$") #'string<))

(defun nelisp-mcu-corpus--forms (file)
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defun nelisp-mcu-corpus--host (file)
  (with-temp-buffer
    (let* ((emacs (expand-file-name invocation-name invocation-directory))
           (args (list emacs "-Q" "--batch"
                       "-l" (expand-file-name "nelisp-mcu-host-shim.el"
                                              nelisp-mcu-corpus-test-directory)
                       "-l" file))
           ;; macOS has no `timeout'; there the test runner's own limit holds.
           (command (if (executable-find "timeout") `("timeout" "5s" ,@args) args))
           (status (apply #'call-process (car command) nil t nil (cdr command))))
      (unless (and (integerp status) (= status 0))
        (error "GNU Emacs failed for %s (status %S): %s" file status (buffer-string)))
      (let ((out (buffer-string)))
        (unless (and (string-match "\\`\\(?:.*\n\\)+MCU-DONE\n\\'" out)
                     (= (how-many "MCU-DONE" 0 (length out)) 1))
          (error "Host transcript must contain output and one terminal record: %s %S" file out))
        out))))

(ert-deftest nelisp-mcu-corpus-host-all ()
  (should (>= (length nelisp-mcu-corpus-files) 15))
  (dolist (file nelisp-mcu-corpus-files)
    (should (nelisp-mcu-corpus--host file))))

(defun nelisp-mcu-corpus--simavr (device hex timeout-seconds)
  "Run HEX asynchronously until an output terminal record or timeout."
  (let ((mcu (if (eq device 'uno) "atmega328p" "atmega2560"))
        (buf (generate-new-buffer " *nelisp-mcu-simavr*")) proc deadline)
    (unwind-protect
        (progn
          (setq proc (make-process :name "nelisp-mcu-simavr" :buffer buf
                                   :command (list "simavr" "-m" mcu "-f" "16000000" hex)
                                   :noquery t :connection-type 'pipe)
                deadline (+ (float-time) timeout-seconds))
          (let (raw out)
            (while (and (process-live-p proc) (< (float-time) deadline) (not out))
              (accept-process-output proc 0.05)
              (setq raw (with-current-buffer buf (buffer-string))
                    out (nelisp-mcu-corpus--normalize-simavr raw)
                    out (and (string-match "\\(?:\\`\\|\n\\)\\(MCU-\\(?:DONE\\|ERROR [^\n]+\\)\n\\)\\'" out)
                             out)))
            (when (process-live-p proc) (delete-process proc))
            (unless out (error "simavr timeout or missing terminal record: %s" raw))
            out))
      (when (process-live-p proc) (delete-process proc))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(defun nelisp-mcu-corpus--normalize-simavr (raw)
  "Normalize simavr ANSI and its dot-for-LF console rendering in RAW."
  (let ((s (replace-regexp-in-string "\e\\[[0-9;]*[[:alpha:]]" "" raw)))
    (setq s (replace-regexp-in-string "\\.\\(?:\n\\|\\'\\)" "\n" s))
    (setq s (replace-regexp-in-string "\r" "" s))
    (let ((end (string-match "\\(?:MCU-DONE\\|MCU-ERROR [^\n]+\\)\n" s)))
      (if end (substring s 0 (match-end 0)) s))))

(defun nelisp-mcu-corpus--parse-stats (transcript)
  "Return (:transcript ... :stack-watermark ... :gc-count ... :gc-max-pause-cycles ...).
An optional validated MCU-STATS record immediately before MCU-DONE is removed
from the canonical transcript."
  (if (string-match "\\(?:\\`\\|\n\\)MCU-STATS \\([0-9A-Fa-f]\\{4\\}\\) \\([0-9A-Fa-f]\\{4\\}\\) \\([0-9A-Fa-f]\\{4\\}\\)\nMCU-DONE\n\\'" transcript)
      (let ((stack (string-to-number (match-string 1 transcript) 16))
            (count (string-to-number (match-string 2 transcript) 16))
            (ticks (string-to-number (match-string 3 transcript) 16)))
        (list :transcript (concat (substring transcript 0 (match-beginning 0))
                                  "\nMCU-DONE\n")
              :stack-watermark stack :gc-count count
              :gc-max-pause-cycles (* ticks 64)))
    (list :transcript transcript)))

(defun nelisp-mcu-corpus--compile-run (file device)
  (require 'nelisp-mcu-aot)
  (let* ((forms (nelisp-mcu-corpus--forms file))
         (dir (make-temp-file "nelisp-mcu-a2-" t))
         (prefix (expand-file-name "image" dir)) artifact)
    (unwind-protect
        (progn
          (setq artifact (nelisp-mcu-aot-compile forms device prefix))
          (let* ((parsed (nelisp-mcu-corpus--parse-stats
                          (nelisp-mcu-corpus--simavr device (plist-get artifact :hex) 3)))
                 (manifest (plist-get artifact :manifest)))
            (when (plist-get parsed :stack-watermark)
              (with-temp-buffer
                (insert-file-contents manifest)
                (goto-char (point-max))
                (insert (format "stack-watermark=%d\ngc-count=%d\ngc-max-pause-cycles=%d\n"
                                (plist-get parsed :stack-watermark)
                                (plist-get parsed :gc-count)
                                (plist-get parsed :gc-max-pause-cycles)))
                (write-region (point-min) (point-max) manifest nil 'silent)))
            (when nelisp-mcu-corpus-artifact-directory
              (copy-file manifest (expand-file-name
                                   (format "%s-%s.manifest" (file-name-base file) device)
                                   nelisp-mcu-corpus-artifact-directory) t))
            (append parsed (list :flash (plist-get artifact :flash-bytes)
                                 :sram (plist-get artifact :sram-bytes)))))
      (delete-directory dir t))))

(defun nelisp-mcu-corpus--compare (expected actual)
  "Require ACTUAL to equal the complete canonical EXPECTED transcript."
  (should (equal actual expected)))

(ert-deftest nelisp-mcu-corpus-simavr-normalization ()
  (should (equal (nelisp-mcu-corpus--normalize-simavr
                  "\e[32m8192.\n\e[0m\e[32mMCU-DONE.\n\e[0m")
                 "8192\nMCU-DONE\n")))

(ert-deftest nelisp-mcu-corpus-stats-parser ()
  (should (equal (nelisp-mcu-corpus--parse-stats
                  "7\nMCU-STATS 0012 0003 000A\nMCU-DONE\n")
                 '(:transcript "7\nMCU-DONE\n" :stack-watermark 18
                   :gc-count 3 :gc-max-pause-cycles 640)))
  (should (equal (nelisp-mcu-corpus--parse-stats "7\nMCU-DONE\n")
                 '(:transcript "7\nMCU-DONE\n"))))

(ert-deftest nelisp-mcu-corpus-aot-both-devices ()
  (skip-unless (executable-find "simavr"))
  (let ((stats (list (list 'uno 0 0 0) (list 'mega 0 0 0))))
    (dolist (file nelisp-mcu-corpus-files)
      (unless (string-match-p "overflow-runtime\\|capacity" file)
      (let ((host (nelisp-mcu-corpus--host file)))
          (dolist (device '(uno mega))
            (let* ((run (nelisp-mcu-corpus--compile-run file device))
                   (target (plist-get run :transcript)))
              (nelisp-mcu-corpus--compare host target)
              (let ((row (assq device stats)))
                (setcar (cdr row) (1+ (cadr row)))
                (setcar (cddr row) (max (nth 2 row) (or (plist-get run :flash) 0)))
                (setcar (cdddr row) (max (nth 3 row) (or (plist-get run :sram) 0)))
                (when (member (file-name-nondirectory file)
                              '("23-gc-pressure.el" "25-closure-gc-apply.el"))
                  (should (plist-member run :gc-count))
                  (should (> (plist-get run :gc-count) 0))
                  (should (> (plist-get run :gc-max-pause-cycles) 0)))))))))
    (dolist (row stats) (message "GATE-COUNT device=%s cases=%d max-flash=%d max-sram=%d"
                                 (car row) (nth 1 row) (nth 2 row) (nth 3 row)))))

(ert-deftest nelisp-mcu-corpus-a2a-01-12 ()
  (skip-unless (executable-find "simavr"))
  (let ((stats (list (list 'uno 0 0 0) (list 'mega 0 0 0))))
    (dolist (file (cl-subseq nelisp-mcu-corpus-files 0 12))
      (let ((expected (nelisp-mcu-corpus--host file)))
        (dolist (device '(uno mega))
          (let* ((run (nelisp-mcu-corpus--compile-run file device))
                 (actual (plist-get run :transcript))
                 (row (assq device stats)))
            (nelisp-mcu-corpus--compare expected actual)
            (setcar (cdr row) (1+ (cadr row)))
            (setcar (cddr row) (max (nth 2 row) (plist-get run :flash)))
            (setcar (cdddr row) (max (nth 3 row) (plist-get run :sram)))))))
    (dolist (row stats)
      (message "GATE-COUNT A2a device=%s cases=%d max-flash=%d max-sram=%d"
               (car row) (nth 1 row) (nth 2 row) (nth 3 row)))))

(ert-deftest nelisp-mcu-corpus-overflow-profile-error ()
  (skip-unless (executable-find "simavr"))
  (let ((file (expand-file-name "20-overflow-runtime.el" nelisp-mcu-corpus-directory)))
    (should (string-match-p "8192" (nelisp-mcu-corpus--host file)))
    (dolist (device '(uno mega))
      (let* ((run (nelisp-mcu-corpus--compile-run file device))
             (out (plist-get run :transcript)))
        (nelisp-mcu-corpus--compare "MCU-ERROR nelisp-mcu-integer-range\n" out)))))

(ert-deftest nelisp-mcu-corpus-overflow-wraparound-mutation ()
  (skip-unless (executable-find "simavr"))
  (require 'nelisp-mcu-aot)
  (require 'nelisp-mcu-avr-runtime)
  (let* ((file (expand-file-name "20-overflow-runtime.el" nelisp-mcu-corpus-directory))
         (forms (nelisp-mcu-corpus--forms file))
         (dir (make-temp-file "nelisp-mcu-mutant-" t))
         (prefix (expand-file-name "image" dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'nelisp-mcu-avr-runtime--guard-integer-overflow)
                   (lambda (&rest _args) nil)))
          (let* ((artifact (nelisp-mcu-aot-compile forms 'uno prefix))
                 (parsed (nelisp-mcu-corpus--parse-stats
                          (nelisp-mcu-corpus--simavr 'uno (plist-get artifact :hex) 3)))
                 (mutant (plist-get parsed :transcript)))
            (nelisp-mcu-corpus--compare "-8192\nMCU-DONE\n" mutant)
            (should-error
             (nelisp-mcu-corpus--compare "MCU-ERROR nelisp-mcu-integer-range\n" mutant)
             :type 'ert-test-failed)))
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-corpus-capacity-profile-error ()
  (skip-unless (executable-find "simavr"))
  (require 'nelisp-mcu-aot)
  (let* ((file (expand-file-name "21-capacity.el" nelisp-mcu-corpus-directory))
         (forms (nelisp-mcu-corpus--forms file))
         (dir (make-temp-file "nelisp-mcu-capacity-" t))
         (prefix (expand-file-name "image" dir)))
    (unwind-protect
        (progn
          (should-error (nelisp-mcu-aot-compile forms 'uno prefix '(:cons-cells 520))
                        :type 'nelisp-mcu-capacity)
          (let* ((artifact (nelisp-mcu-aot-compile forms 'mega prefix '(:cons-cells 520)))
                 (out (plist-get (nelisp-mcu-corpus--parse-stats
                                  (nelisp-mcu-corpus--simavr 'mega (plist-get artifact :hex) 3))
                                 :transcript))
                 (expected (nelisp-mcu-corpus--host file)))
            (should (equal out expected))))
      (delete-directory dir t))))

(ert-deftest nelisp-mcu-corpus-mega-far-flash-code-and-literal ()
  (skip-unless (executable-find "simavr"))
  (require 'nelisp-mcu-aot)
  (let* ((dir (make-temp-file "nelisp-mcu-far-flash-" t))
         (prefix (expand-file-name "image" dir))
         (string "above 128 KiB")
         (original-label (symbol-function 'nelisp-mcu-avr-label))
         code-address literal-address artifact parsed)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'nelisp-mcu-avr-label)
                     (lambda (asm name)
                       (when (eq name 'mcu-fn-far-test)
                         (setf (nelisp-mcu-avr-asm-bytes asm)
                               (concat (nelisp-mcu-avr-asm-bytes asm)
                                       (string-as-unibyte
                                        (make-string (- #x20002
                                                        (nelisp-mcu-avr-pc asm)) 0)))))
                       (when (eq name 'mcu-fn-far-test)
                         (setq code-address (nelisp-mcu-avr-pc asm)))
                       (when (eq name 'mcu-literal-data)
                         (setq literal-address (nelisp-mcu-avr-pc asm)))
                       (funcall original-label asm name))))
            (setq artifact
                  (nelisp-mcu-aot-compile
                   `((defun far-test () (nelisp-mcu-print ,string) 42)
                     (nelisp-mcu-print (far-test)) (nelisp-mcu-done))
                   'mega prefix)))
          (should (> code-address #x20000))
          (should (> literal-address #x20000))
          (setq parsed
                (nelisp-mcu-corpus--parse-stats
                 (nelisp-mcu-corpus--simavr 'mega (plist-get artifact :hex) 3)))
          (should (equal (plist-get parsed :transcript)
                         "\"above 128 KiB\"\n42\nMCU-DONE\n")))
      (delete-directory dir t))))

(provide 'nelisp-mcu-corpus-test)
