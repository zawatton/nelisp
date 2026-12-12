;;; par-process-spawn.el --- Synchronous process spawn parity -*- lexical-binding: t; -*-

(let* ((original-default-directory default-directory)
       (root (file-name-as-directory (make-temp-file "par-process-spawn-" t)))
       (missing-cwd (expand-file-name "missing-cwd/" root))
       (missing-absolute (expand-file-name "missing-absolute" root))
       (missing-lookup "par-process-spawn-missing")
       (non-executable (expand-file-name "not-executable" root))
       (input (expand-file-name "stdin" root))
       (stderr (expand-file-name "stderr" root))
       (command "printf out; printf err >&2; exit 7"))
  (unwind-protect
      (progn
        (write-region "#!/bin/sh\nexit 0\n" nil non-executable nil 'silent)
        (set-file-modes non-executable #o644)
        (write-region "stdin-data" nil input nil 'silent)
        (dolist (function '(call-process process-file))
          (let ((default-directory root)
                (exec-path (cons root exec-path)))
            (dolist (case (list (cons 'missing-absolute missing-absolute)
                                (cons 'missing-lookup missing-lookup)))
              (prin1
               (list function (car case)
                     (condition-case err
                         (funcall function (cdr case) nil t nil)
                       (file-missing (car err))
                       (file-error (car err)))))
              (terpri))
            (dolist (case (list (cons 'non-executable-absolute non-executable)
                                (cons 'non-executable-lookup "not-executable")))
              (prin1
               (list function (car case)
                     (condition-case err
                         (funcall function (cdr case) nil t nil)
                       (file-missing (car err))
                       (file-error (car err)))))
              (terpri)))
          (let ((default-directory missing-cwd))
            (prin1
             (list function 'missing-cwd
                   (condition-case err
                       (funcall function "/bin/true" nil t nil)
                     (file-error
                      (list (car err) (nth 1 err) (nth 2 err)
                            (equal (nth 3 err) default-directory))))))
            (terpri))
          (with-temp-buffer
            (setq default-directory root)
            (let ((status (funcall function "/bin/cat" input t nil)))
              (prin1 (list function 'stdin-file status (buffer-string)))
              (terpri)))
          (with-temp-buffer
            (setq default-directory root)
            (let* ((status (funcall function "/bin/sh" nil (list t stderr) nil
                                    "-c" command))
                   (stdout (buffer-string))
                   (stderr-text
                    (with-temp-buffer
                      (insert-file-contents stderr)
                      (buffer-string))))
              (prin1 (list function 'stderr-file status stdout stderr-text))
              (terpri)))
          (with-temp-buffer
            (setq default-directory original-default-directory)
            (let ((status (funcall function "/bin/sh" nil t nil "-c" command)))
              (prin1 (list function 'merged-stdout status (buffer-string)))
              (terpri))))
        ;; Keep the list destination fast-path probe in the original cwd.
        (with-temp-buffer
          (setq default-directory original-default-directory)
          (let ((status (call-process "/bin/sh" nil '(t nil) nil "-c" command)))
            (prin1 (list 'stderr-discarded status (buffer-string)))
            (terpri)))
        (let* ((default-directory root)
               (directory (directory-file-name root))
               (ambient
                (call-process
                 "/bin/sh" nil nil nil "-c"
                 "printf out; printf err >&2; test \"$PWD\" = \"$1\""
                 "par-process-spawn" directory))
               (process-environment
                (cons "PAR_PROCESS_SPAWN_LOCAL=visible" process-environment))
               (local
                (call-process
                 "/bin/sh" nil nil nil "-c"
                 "test \"$PWD\" = \"$1\" && test \"$PAR_PROCESS_SPAWN_LOCAL\" = visible"
                 "par-process-spawn" directory)))
          (prin1 (list 'discarded-output-nested-cwd ambient local))
          (terpri))
        (with-temp-buffer
          (setenv "PAR_PROCESS_SPAWN_REMOVE" "ambient")
          (setq-local process-environment
                      (append '("PAR_PROCESS_SPAWN_DUP=first"
                                "PAR_PROCESS_SPAWN_DUP=second"
                                "PAR_PROCESS_SPAWN_REMOVE")
                              process-environment))
          (let ((status
                 (process-file
                  "/bin/sh" nil t nil "-c"
                  "printf '%s|%s' \"${PAR_PROCESS_SPAWN_DUP-unset}\" \"${PAR_PROCESS_SPAWN_REMOVE-unset}\"")))
            (prin1 (list 'buffer-local-environment status (buffer-string)))
            (terpri))
          (erase-buffer)
          (setq-local process-environment
                      '("PATH=/bin:/usr/bin" "PAR_PROCESS_SPAWN_REPLACE=present"))
          (let ((status
                 (process-file
                  "/bin/sh" nil t nil "-c"
                  "printf '%s|%s' \"${PAR_PROCESS_SPAWN_REPLACE-unset}\" \"${HOME-unset}\"")))
            (prin1 (list 'replace-environment status (buffer-string)))
            (terpri)))
        (with-temp-buffer
          (setq default-directory root)
          (setq-local process-environment
                      (cons "PWD=/stale-buffer-local-pwd" process-environment))
          (let ((status
                 (call-process "/bin/sh" nil t nil "-c"
                               "if [ \"$PWD\" = \"$1\" ] && [ \"$(pwd)\" = \"$1\" ]; then printf match; else printf mismatch; fi"
                               "par-process-spawn" (directory-file-name root))))
            (prin1 (list 'nested-cwd-buffer-local-pwd status (buffer-string)))
            (terpri)))
        (with-temp-buffer
          (setq-local process-environment '("PAR_PROCESS_SPAWN_LOCAL=visible"))
          (let ((saved (symbol-function 'call-process))
                (seen nil))
            (unwind-protect
                (progn
                  (fset 'call-process
                        (lambda (&rest args)
                          (setq seen
                                (list args (local-variable-p 'process-environment)
                                      (getenv "PAR_PROCESS_SPAWN_LOCAL")))
                          'intercepted))
                  (prin1
                   (list 'process-file-delegates-call-process
                         (process-file "/fixture/program" nil t nil "arg")
                         seen))
                  (terpri))
              (fset 'call-process saved)))))
    (delete-directory root t)))
