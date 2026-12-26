;;; child-exit-report-test.el --- tools/ai/child-exit-report.py -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)

(defconst child-exit-report-test--script
  (expand-file-name "../tools/ai/child-exit-report.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun child-exit-report-test--run (timeout shell)
  "Run SHELL under the report tool; return (STATUS . OUTPUT), or nil.
nil means that this machine cannot trace a process."
  (when (and (executable-find "python3") (executable-find "strace"))
    (with-temp-buffer
      (let ((status (call-process "python3" nil t nil child-exit-report-test--script
                                  "--timeout" timeout "--" "sh" "-c" shell)))
        (unless (string-match-p "PTRACE\\|ptrace" (buffer-string))
          (cons status (buffer-string)))))))

(ert-deftest child-exit-report-names-the-signal-of-a-child ()
  (let ((result (child-exit-report-test--run
                 "60" "sh -c 'kill -SEGV $$' & wait; exit 0")))
    (skip-unless result)
    (should (equal (car result) 3))
    (should (string-match-p "pid [0-9]+ killed by SIGSEGV" (cdr result)))))

(ert-deftest child-exit-report-keeps-the-command-status ()
  (let ((result (child-exit-report-test--run "60" "true & wait; exit 7")))
    (skip-unless result)
    (should (equal (car result) 7))
    (should-not (string-match-p "killed by" (cdr result)))))

(ert-deftest child-exit-report-reports-a-death-before-a-hang ()
  "The parent waits for ever after its child died, as a joiner does."
  (let ((result (child-exit-report-test--run
                 "3" "sh -c 'kill -ABRT $$' & sleep 60")))
    (skip-unless result)
    (should (equal (car result) 3))
    (should (string-match-p "killed by SIGABRT" (cdr result)))
    (should (string-match-p "timeout after 3s" (cdr result)))
    (should-not (string-match-p "SIGKILL" (cdr result)))))

(provide 'child-exit-report-test)
;;; child-exit-report-test.el ends here
