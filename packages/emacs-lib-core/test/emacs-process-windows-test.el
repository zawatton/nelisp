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

(provide 'emacs-process-windows-test)
;;; emacs-process-windows-test.el ends here
