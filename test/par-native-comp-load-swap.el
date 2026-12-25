;;; par-native-comp-load-swap.el --- Native loads retain the ELc history key -*- lexical-binding: t; -*-

(defun par-native-load-swap--run (local request root cache eln &optional no-native default-swap)
  "Load REQUEST in a fresh process of the same engine and print its result."
  (let* ((argv (and local (split-string
                           (nelisp--syscall-read-file "/proc/self/cmdline" t) "\0" t)))
         (dump (cadr (member "--cold-load-from" argv)))
         (program (if local (nelisp--syscall-readlink "/proc/self/exe")
                    (expand-file-name invocation-name invocation-directory)))
         (home (make-temp-file (expand-file-name "home-" root) t))
         (process-environment (copy-sequence process-environment))
         (form `(let ((user-emacs-directory ,(expand-file-name "emacs/" home))
                      (load-no-native ,no-native)
                      (native-comp-eln-load-path ',(list cache)))
                  (when ,local
                    (unless (null nelisp-load-eln-swap)
                      (error "ELN replacement was enabled by default"))
                    (setq nelisp-load-eln-swap (not ,default-swap)))
                  (load ,request nil t)
                  (let ((elc ,(expand-file-name "ncp-only.elc" root))
                        (native (subr-native-elisp-p (symbol-function 'ncp-only))))
                    (when native
                      (unless (equal (gethash ,(file-name-nondirectory eln) comp-eln-to-el-h)
                                     ,(expand-file-name "ncp-only.el" root))
                        (error "Native cache lost its source mapping")))
                    (prin1 (list native
                                 (and (equal (caar load-history) elc)
                                      (file-name-nondirectory (caar load-history)))
                                 (and (equal (symbol-file 'ncp-only 'defun) elc)
                                      (file-name-nondirectory elc))
                                 (ncp-only))))
                  (terpri)
                  (kill-emacs 0))))
    (setenv "HOME" home)
    (with-temp-buffer
      (let ((status (apply #'call-process program nil (list t nil) nil
                           (append (if local
                                       (list "--cold-load-from" (expand-file-name dump))
                                     '("-Q" "--batch"))
                                   (list "--eval" (prin1-to-string
                                                   (if local
                                                       `(progn (nemacs-runtime-dump-reinit) ,form)
                                                     form)))))))
        (unless (and (eql status 0) (string-prefix-p "(" (buffer-string)))
          (error "Fresh load of %s failed (%S): %s" request status (buffer-string)))
        (car (read-from-string (buffer-string)))))))

(let* ((root (make-temp-file "par-native-load-swap-" t))
       (home (expand-file-name "home/" root))
       (user-emacs-directory (expand-file-name "emacs/" home))
       (cache (expand-file-name "eln/" root))
       (native-comp-eln-load-path (list cache))
       (process-environment (copy-sequence process-environment))
       (base (expand-file-name "ncp-only" root))
       (source (concat base ".el"))
       (elc (concat base ".elc"))
       (contents ";;; -*- lexical-binding: t -*-\n(defun ncp-only () 42)\n")
       (local (fboundp 'nelisp--native-subr-create)))
  (unwind-protect
      (progn
        (make-directory home t)
        (setenv "HOME" home)
        (require 'bytecomp)
        (write-region contents nil source nil 'silent)
        (unless (byte-compile-file source) (error "Byte compilation failed"))
        (let ((eln (native-compile source))
              (older '(26000 0))
              (newer '(26000 1)))
          (dolist (test '(default suffixless explicit no-native newer-elc newer-eln
                          missing-source edited-source other-abi))
            (set-file-times elc (if (eq test 'newer-elc) newer older))
            (set-file-times eln (if (eq test 'newer-elc) older newer))
            (pcase test
              ('missing-source (rename-file source (concat source ".saved")))
              ('edited-source (write-region (concat contents "; renamed hash\n")
                                            nil source nil 'silent))
              ('other-abi
               (write-region contents nil source nil 'silent)
               (let ((parent (file-name-directory eln)))
                 (rename-file (directory-file-name parent)
                              (concat (directory-file-name parent) "-other-abi")))))
            (prin1 (cons test (par-native-load-swap--run
                               local (if (eq test 'explicit) elc base) root cache eln
                               (or (eq test 'no-native) (and (not local) (eq test 'default)))
                               (eq test 'default))))
            (terpri)
            (when (eq test 'missing-source)
              (rename-file (concat source ".saved") source))))
        (let* ((file (expand-file-name "command.el" root))
               (nelisp-load-eln-swap nil)
               (buffer (find-file-noselect file)))
          (unwind-protect
              (with-current-buffer buffer
                (insert ";;; -*- lexical-binding: t; -*-\n(defun ncp-command () 37)\n")
                (save-buffer)
                (emacs-lisp-native-compile-and-load)
                (prin1 (list 'compile-and-load
                             (native-comp-function-p (symbol-function 'ncp-command))
                             (ncp-command)))
                (terpri))
            (kill-buffer buffer))))
    (delete-directory root t)))
