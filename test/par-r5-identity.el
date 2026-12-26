;;; -*- lexical-binding: t; -*-
(if (getenv "PAR_R5_IDENTITY_CHILD")
    (let ((login (user-login-name))
          (email (getenv "EMAIL"))
          (host "mail.example.invalid"))
      (prin1
       (list (if (or (getenv "LOGNAME") (getenv "USER"))
                 login
               (equal login (user-login-name (user-uid))))
             (if (getenv "NAME") user-full-name
               (equal user-full-name (or (user-full-name (user-uid)) "unknown")))
             (equal user-mail-address
                    (or email (concat login "@" (system-name))))
             (let ((mail-host-address host))
               (custom-reevaluate-setting 'user-mail-address)
               (equal user-mail-address (or email (concat login "@" host))))))
      (terpri))
  (let* ((file load-file-name)
         (program (expand-file-name invocation-name invocation-directory))
         (ne (fboundp 'nemacs-runtime-dump-reinit))
         (dump (expand-file-name
                (if (string= invocation-name "nelisp-dynamic")
                    "../build/nemacs-runtime-dynamic.dump"
                  "../build/nemacs-runtime.dump")
                invocation-directory))

         (args (if ne
                   (list "--cold-load-from" dump "--eval"
                         (format "(progn (nemacs-runtime-dump-reinit) (load %S nil t t t) (kill-emacs 0))" file))
                 (list "--batch" "-Q" "-l" file))))
    (dolist (env '(("Log.Mixed" "User.Mixed" "Full McName" nil)
                   (nil "User.Mixed" "Full McName" nil)
                   ("" "User.Mixed" "Full McName" "public@example.invalid")
                   (nil nil nil nil)))
      (let ((names '("LOGNAME" "USER" "NAME" "EMAIL")) unset assignments)
        (while names
          (let ((name (pop names)) (value (pop env)))
            (if value
                (push (concat name "=" value) assignments)
              (setq unset (append unset (list "-u" name))))))
        (with-temp-buffer
          (let ((status (apply #'call-process "env" nil t nil
                               (append unset '("PAR_R5_IDENTITY_CHILD=1")
                                       assignments (list program) args))))
            (if (eq status 0) (princ (buffer-string))
              (prin1 (list 'child-exit status))
              (terpri))))))))
