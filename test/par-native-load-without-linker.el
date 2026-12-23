;;; par-native-load-without-linker.el --- Load an ELN without a linker -*- lexical-binding: t; -*-

(let* ((directory (make-temp-file "par-eln-without-linker-" t))
       (source (expand-file-name "leaf.el" directory))
       (artifact (expand-file-name "leaf.eln" directory))
       (local (fboundp 'nelisp--native-subr-create))
       (program (if local (nelisp--syscall-readlink "/proc/self/exe")
                  (expand-file-name invocation-name invocation-directory)))
       (arguments (when local
                    (split-string (nelisp--syscall-read-file "/proc/self/cmdline" t)
                                  "\0" t)))
       (dump (cadr (member "--cold-load-from" arguments))))
  (unwind-protect
      (progn
        (write-region ";;; -*- lexical-binding: t; -*-\n(defun par-eln-without-linker-leaf () 37)\n"
                      nil source nil 'silent)
        (native-compile source artifact)
        (let* ((process-environment (copy-sequence process-environment))
               (form `(progn
                        ,@(when local '((nemacs-runtime-dump-reinit)))
                        (let ((exec-path nil))
                          (unless (equal (getenv "PATH") "") (error "PATH is not empty"))
                          (native-elisp-load ,artifact)
                          ,@(when local
                              '((when (featurep 'nelisp-comp)
                                  (error "Loading ELN initialized the compiler"))))
                          (prin1 (list (native-comp-function-p
                                        (symbol-function 'par-eln-without-linker-leaf))
                                       (par-eln-without-linker-leaf)))
                          (terpri))
                        (kill-emacs 0))))
          (setenv "PATH" "")
          (with-temp-buffer
            (unless (eq 0 (apply #'call-process program nil t nil
                                 (append (if local
                                             (list "--cold-load-from" dump)
                                           '("-Q" "--batch"))
                                         (list "--eval" (prin1-to-string form)))))
              (error "ELN load failed: %s" (buffer-string)))
            (princ (buffer-string)))))
    (delete-directory directory t)))
