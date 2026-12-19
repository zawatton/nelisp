;;; emacs-process-windows-test.el --- Windows process backend tests -*- lexical-binding: t; -*-

;; These run only on a native Windows runtime (`system-type' windows-nt) with
;; emacs-process.el and emacs-process-windows.el loaded and
;; `emacs-process-windows-install' called.

(require 'ert)

(ert-deftest emacs-process-windows-exit-code ()
  (skip-unless (eq system-type 'windows-nt))
  (should (= 7 (call-process "cmd" nil nil nil "/c" "exit 7")))
  (should (= 0 (call-process "cmd" nil nil nil "/c" "exit 0"))))

(ert-deftest emacs-process-windows-output-crlf ()
  (skip-unless (eq system-type 'windows-nt))
  (with-temp-buffer
    (should (= 0 (call-process "cmd" nil t nil "/c" "echo hi")))
    (should (equal "hi\n" (buffer-string)))))

(ert-deftest emacs-process-windows-quoting-and-env ()
  (skip-unless (eq system-type 'windows-nt))
  (with-temp-buffer
    (call-process "cmd" nil t nil "/c" "echo" "a b" "c\"d")
    (should (equal "\"a b\" \"c\\\"d\"\n" (buffer-string))))
  (let ((process-environment (cons "EPW_TEST=bar" process-environment)))
    (with-temp-buffer
      (call-process "cmd" nil t nil "/c" "echo %EPW_TEST%")
      (should (equal "bar\n" (buffer-string))))))

(ert-deftest emacs-process-windows-only-exe-suffixes-execute ()
  (skip-unless (eq system-type 'windows-nt))
  (should (emacs-process-windows-executable-file-p "C:/Windows/System32/cmd.exe"))
  (should-not (emacs-process-windows-executable-file-p "C:/Windows/win.ini")))

(ert-deftest emacs-process-windows-emacs-pid ()
  (skip-unless (eq system-type 'windows-nt))
  (with-temp-buffer
    (call-process "tasklist" nil t nil "/nh" "/fo" "csv" "/fi"
                  (format "PID eq %d" (emacs-pid)))
    (should (string-search (format "\"%d\"" (emacs-pid)) (buffer-string)))))

(ert-deftest emacs-process-windows-async-filter-sentinel ()
  (skip-unless (eq system-type 'windows-nt))
  (let* ((out "") (events nil)
         (p (make-process :name "epw" :command '("cmd" "/c" "echo hi& exit 5")
                          :filter (lambda (_ s) (setq out (concat out s)))
                          :sentinel (lambda (_ e) (push e events))))
         (n 0))
    (while (and (process-live-p p) (< n 200))
      (accept-process-output p 0.05) (setq n (1+ n)))
    (accept-process-output p 0.05)
    (should (eq 'exit (process-status p)))
    (should (= 5 (process-exit-status p)))
    (should (equal "hi\n" out))
    (should (equal '("exited abnormally with code 5\n") events))))

(ert-deftest emacs-process-windows-call-process-separates-stderr ()
  (skip-unless (eq system-type 'windows-nt))
  (let ((file (make-temp-file "epw")))
    (unwind-protect
        (dolist (case (list (list '(t nil) "out\n" "")
                            (list (list t file) "out\n" "err \r\n")
                            (list '(t t) "err \nout\n" "")))
          (write-region "" nil file nil 'silent)
          (with-temp-buffer
            (should (= 3 (call-process "cmd" nil (car case) nil "/c"
                                       "echo err 1>&2& echo out& exit 3")))
            (should (equal (nth 1 case) (buffer-string))))
          (should (equal (nth 2 case) (with-temp-buffer
                                        (insert-file-contents-literally file)
                                        (buffer-string)))))
      (delete-file file))))

(ert-deftest emacs-process-windows-make-process-separates-stderr ()
  (skip-unless (eq system-type 'windows-nt))
  (with-temp-buffer
    (let* ((out "") (errors (current-buffer)) (n 0)
           ;; More than a pipe holds, so an undrained stderr would hang.
           (p (make-process
               :name "epw" :stderr errors
               :command '("cmd" "/c" "(for /L %i in (1,1,2000) do @echo line %i 1>&2)& echo out")
               :filter (lambda (_ s) (setq out (concat out s))))))
      (while (and (process-live-p p) (< n 600))
        (accept-process-output p 0.05) (setq n (1+ n)))
      (accept-process-output p 0.05)
      (should (equal "out\n" out))
      (should (= 2000 (count-lines (point-min) (point-max)))))))

(ert-deftest emacs-process-windows-shell-follows-environment ()
  (skip-unless (eq system-type 'windows-nt))
  (unwind-protect
      (dolist (case '((nil "/c" t) ("C:/no-such-shell.exe" "/c" t)
                      ("C:/Windows/System32/where.exe" "-c" nil)))
        (let ((process-environment
               (cons (if (car case) (concat "SHELL=" (car case)) "SHELL")
                     process-environment)))
          (emacs-process-windows-init-shell)
          (should (equal (cdr case)
                         (list shell-command-switch w32-allow-system-shell)))
          ;; GNU's startup check displays this buffer when it has a warning.
          (w32-check-shell-configuration)
          (should-not (get-buffer "*Shell Configuration*"))))
    (emacs-process-windows-init-shell)))

(ert-deftest emacs-process-windows-test-cmd-quotes ()
  "cmd.exe sees the double quotes of a shell command unchanged."
  (skip-unless (eq system-type 'windows-nt))
  (let ((cmd (or (getenv "ComSpec") (getenv "COMSPEC"))))
    (should (equal (with-temp-buffer
                     (call-process cmd nil t nil "/c" "echo \"a b\" & echo \"c\"")
                     (buffer-string))
                   "\"a b\" \n\"c\"\n"))
    ;; A quoted program followed by a quoted argument: cmd.exe would drop the
    ;; first and the last quote without /s.
    (should (equal (with-temp-buffer
                     (call-process cmd nil t nil "/c"
                                   (format "\"%s\" /c echo \"x  y\"" cmd))
                     (buffer-string))
                   "\"x  y\"\n"))))

(ert-deftest emacs-process-windows-test-shell-commands-use-shell ()
  "Every shell entry point runs `shell-file-name' and keeps the quotes."
  (skip-unless (eq system-type 'windows-nt))
  (dolist (shell (list (cons (or (getenv "ComSpec") (getenv "COMSPEC")) "/c")
                       (cons (executable-find "powershell.exe") "-Command")))
    (when (car shell)
      (let* ((shell-file-name (car shell))
             (shell-command-switch (cdr shell))
             (powershell (equal (cdr shell) "-Command"))
             (command (if powershell "Write-Output \"a  b\"" "echo \"a  b\""))
             (want (if powershell "a  b\n" "\"a  b\"\n")))
        (should (equal (shell-command-to-string command) want))
        (dolist (run (list (lambda () (shell-command command t))
                           (lambda () (call-process-shell-command command nil t))
                           (lambda () (process-file-shell-command command nil t))))
          (should (equal (with-temp-buffer (funcall run) (buffer-string))
                         want)))))))

(provide 'emacs-process-windows-test)
;;; emacs-process-windows-test.el ends here
