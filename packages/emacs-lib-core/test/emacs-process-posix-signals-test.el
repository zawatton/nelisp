;;; emacs-process-posix-signals-test.el --- POSIX signal regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'emacs-process-posix-signals)

(ert-deftest emacs-process-posix-signals-falls-back-to-child-pid ()
  (let ((process 'mock-process)
        signaled)
    (cl-letf (((symbol-function 'emacs-process--native-pid)
               (lambda (_process) 4242))
              ((symbol-function 'emacs-process--native-metadata)
               (lambda (_process _key) nil))
              ((symbol-function 'emacs-process--native-set-metadata)
               (lambda (&rest _args) nil))
              ((symbol-function 'emacs-process-posix--syscall)
               (lambda (_linux _darwin _pid _arg1 _arg2) 1))
              ((symbol-function 'emacs-process-posix--signal)
               (lambda (target signal)
                 (setq signaled (list target signal))
                 0)))
      (should (eq process (emacs-process-posix--send process 'KILL nil)))
      (should (eq process (car signaled)))
      (should (eq 'KILL (cadr signaled))))))

(provide 'emacs-process-posix-signals-test)
;;; emacs-process-posix-signals-test.el ends here
