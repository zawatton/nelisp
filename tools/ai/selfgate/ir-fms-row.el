;;; ir-fms-row.el --- First synchronous Flymake pass -*- lexical-binding: t; -*-

(require 'flymake)

(defun selfgate-fms (n)
  "Start both stock Emacs Lisp backends on 300 lines, N times."
  ;; The file skeleton contributes four notes in addition to the 150
  ;; missing docstrings.  Validate after closing the measured interval.
  (with-temp-buffer
    (dotimes (i 150)
      (insert (format "(defun sample-%d (x)\n  (+ x 1))\n" i)))
    (setq buffer-file-name (expand-file-name "~/sample.el"))
    (goto-char (point-min))
    (emacs-lisp-mode)
    ;; Only the synthetic buffer is trusted for the compiler subprocess.
    (setq-local trusted-content :all)
    (let ((flymake-start-on-flymake-mode nil))
      (flymake-mode 1))
    (pcf-ir-request 0)
    (dotimes (_ n) (flymake-start))
    (pcf-ir-request 1)
    (unless (and (memq 'elisp-flymake-byte-compile (flymake-running-backends))
                 (memq 'elisp-flymake-checkdoc (flymake-reporting-backends))
                 (= (length (flymake-diagnostics)) 154))
      (error "Incomplete Flymake run: %S %S %S" (flymake-running-backends)
             (flymake-reporting-backends) (flymake-disabled-backends)))
    (princ "IR-ROW-COMPLETE\n")))
