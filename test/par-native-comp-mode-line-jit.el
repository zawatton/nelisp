;;; par-native-comp-mode-line-jit.el --- Deferred replacement of mode-line segments -*- lexical-binding: t; -*-

(load (expand-file-name "native-comp-mode-line-workload.el"
                        (file-name-directory load-file-name)) nil t t)

(if (and noninteractive (not (fboundp 'nelisp--native-subr-create)))
    ;; GNU's C JIT trigger needs its real interactive event loop.
    (let ((output (generate-new-buffer " *nc-mode-line-daemon*"))
          (runtime (make-temp-file "nc-mode-line-daemon-" t)))
      (unwind-protect
          (let ((process-environment (copy-sequence process-environment)))
            (setenv "XDG_RUNTIME_DIR" runtime)
            (unless (eq 0 (call-process (expand-file-name invocation-name invocation-directory)
                                        nil output nil "-Q" "--fg-daemon=nc-mode-line-par"
                                        "-l" load-file-name))
              (error "GNU deferred load failed: %s" (with-current-buffer output (buffer-string))))
            (with-current-buffer output
              (goto-char (point-min))
              (unless (re-search-forward "^(49 t)$" nil t)
                (error "GNU daemon did not complete the parity fixture")))
            (princ "(49 t)\n"))
        (kill-buffer output)
        (delete-directory runtime t)))
  (let ((result (nc-mode-line-run 1 'jit t))
        (daemon (not (fboundp 'nelisp--native-subr-create))))
    (let ((standard-output (if daemon #'external-debugging-output standard-output)))
      (prin1 (list (car result) t))
      (terpri))
    (when daemon (kill-emacs 0))))
