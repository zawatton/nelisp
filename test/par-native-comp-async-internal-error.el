;;; par-native-comp-async-internal-error.el --- Quiet worker failures -*- lexical-binding: t; -*-

(require 'comp-run)

(let* ((root (make-temp-file "par-async-internal-" t))
       (process-environment (copy-sequence process-environment))
       (user-emacs-directory (file-name-as-directory root))
       (native-comp-eln-load-path (list (expand-file-name "cache" root)))
       (native-comp-async-report-warnings-errors t)
       (local (fboundp 'nelisp--native-subr-create))
       (dynamic (and local (executable-find "ld")
                     (condition-case nil (progn (nl-ffi-call "dlerror") t) (error nil))))
       (inject
        (lambda (command)
          (let ((program (car (last command))))
            (with-temp-buffer
              (insert-file-contents program)
              (goto-char (point-min))
              (forward-line 1)
              (insert
               "(with-eval-after-load 'nelisp-comp\n"
               "  (advice-add 'native-compile :before\n"
               "    (lambda (source &rest _)\n"
               "      (when (stringp source)\n"
               "        (signal (intern (file-name-base source)) '(\"injected compiler error\"))))))\n")
              (write-region nil nil program nil 'silent)))
          command))
       (done nil)
       (native-comp-async-all-done-hook (list (lambda () (setq done t))))
       files)
  (unwind-protect
      (progn
        (setenv "HOME" root)
        (when (and local (equal (getenv "NELISP_TEST_REQUIRE_ELN") "1") (not dynamic))
          (error "This test requires a working native loader and linker"))
        (when dynamic (advice-add 'nelisp-comp-async--command :filter-return inject))
        (dolist (kind '(error native-ice cl-assertion-failed))
          (let ((file (expand-file-name (format "%s.el" kind) root)))
            (with-temp-file file
              (insert (format ";;; -*- lexical-binding: t; -*-\n(defun par-internal-%s () 17)\n" kind)))
            (push file files)))
        (let ((deadline (+ (float-time) 100)))
          (native-compile-async files)
          (while (and (not done) (< (float-time) deadline)) (sleep-for 0.02)))
        (unless done (error "Compiler workers did not finish"))
        (when dynamic
          (unless (and (not (get-buffer "*Warnings*"))
                       (cl-every (lambda (file)
                                   (string-search "injected compiler error"
                                                  (or (gethash file comp-no-native-file-h) "")))
                                 files)
                       (not (directory-files-recursively
                             (car native-comp-eln-load-path) "\\.eln\\'")))
            (error "An internal compiler error did not fall back quietly"))
          (native-compile-async files)
          (sleep-for 0.06)
          (unless (and (null comp-files-queue) (zerop (comp--async-runnings)))
            (error "An internal compiler error was retried")))
        (prin1 t)
        (terpri))
    (when dynamic (advice-remove 'nelisp-comp-async--command inject))
    (delete-directory root t)))
