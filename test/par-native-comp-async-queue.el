;;; par-native-comp-async-queue.el --- Public async compilation -*- lexical-binding: t; -*-

(require 'comp-run)
(require 'comp)

(let* ((root (make-temp-file "par-native-async-" t))
       (process-environment (copy-sequence process-environment))
       (user-emacs-directory (file-name-as-directory root))
       (cache (expand-file-name "eln-cache" root))
       (tree (expand-file-name "tree" root))
       (nested (expand-file-name "nested" tree))
       (a (expand-file-name "a.el" root))
       (b (expand-file-name "b.el" root))
       (c (expand-file-name "c.el" tree))
       (d (expand-file-name "d.el" nested))
       (native-comp-eln-load-path (list cache))
       (native-comp-async-report-warnings-errors nil)
       (native-comp-jit-compilation nil)
       (local (fboundp 'nelisp--native-subr-create))
       (broken (equal (getenv "NELISP_TEST_BREAK_ELN_PROBE") "1"))
       (require-native (equal (getenv "NELISP_TEST_REQUIRE_ELN") "1"))
       (break-loader
        (lambda (command)
          (let ((program (car (last command))))
            (with-temp-buffer
              (insert-file-contents program)
              (goto-char (point-min))
              (forward-line 1)
              (insert "(require 'emacs-cc-comp-2)\n"
                      "(advice-add 'native-elisp-load :override #'ignore)\n")
              (write-region nil nil program nil 'silent)))
          command))
       ;; Check the loader and linker directly.  Availability and the
       ;; async outputs are both under test, so neither is the oracle.
       (expected (or (not local)
                     (and (not broken)
                          (eq system-type 'gnu/linux)
                          (string-prefix-p "x86_64" system-configuration)
                          (executable-find "ld")
                          (condition-case nil
                              (progn (nl-ffi-call "dlerror") t)
                            (error nil)))))
       (done 0)
       (native-comp-async-all-done-hook (list (lambda () (setq done (1+ done)))))
       (deadline (+ (float-time) 120)))
  (unwind-protect
      (progn
        (setenv "HOME" root)
        (make-directory nested t)
        (dolist (file (list a b c d))
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun par-async-" (file-name-base file) " () 17)\n")))
        (when (and local broken)
          (advice-add 'nelisp-comp-async--command :filter-return break-loader))
        (let* ((list-result (native-compile-async (list a b) nil))
               (directory-result (native-compile-async tree nil))
               (tree-result (native-compile-async tree t))
               available)
          (while (and (zerop done) (< (float-time) deadline))
            (sleep-for 0.02))
          (setq available (native-comp-available-p))
          (unless (and (> done 0) (null comp-files-queue)
                       (zerop (comp--async-runnings)) (null comp-async-compilation)
                       (null native-comp-jit-compilation))
            (error "Async compilation did not drain its queue"))
          (when (and local require-native (not broken) (not expected))
            (error "This test requires a working native loader and linker"))
          (unless (eq available (not local))
            (error "Availability %S differs from expected %S" available (not local)))
          (dolist (file (list a b c d))
            (when local
              (with-current-buffer comp-async-buffer-name
                (let ((message (if expected "compiled to " "retaining Lisp code (")))
                  (unless (string-search (concat file ": " message) (buffer-string))
                    (error "Missing worker outcome in the async log for %s" file)))))
            (let* ((relative (comp-el-to-eln-rel-filename file))
                   (output (expand-file-name relative
                                            (expand-file-name comp-native-version-dir cache))))
              (if expected
                  (progn
                    (unless (file-regular-p output)
                      (error "Missing cache artifact %s" relative))
                    (when local
                      (native-elisp-load output)
                      (let ((function (symbol-function
                                       (intern (concat "par-async-" (file-name-base file))))))
                        (unless (and (native-comp-function-p function)
                                     (eql (funcall function) 17))
                          (error "Cache artifact did not install native code: %s" relative)))))
                (unless (and (not (file-exists-p output))
                             (gethash file comp-no-native-file-h))
                  (error "Unavailable compiler failed to record fallback")))))
          (when (and (not expected) (file-directory-p cache)
                     (directory-files-recursively cache "\\.eln\\'"))
            (error "Unavailable compiler left an ELN in the cache"))
          ;; The same fixture runs on the static reader, where the loader
          ;; is unavailable. Check the fallback separately above.
          (prin1 (list list-result directory-result tree-result
                       (eq available (not local))
                       (null comp-files-queue)))
          (terpri)))
    (when (and local broken)
      (advice-remove 'nelisp-comp-async--command break-loader))
    (delete-directory root t)))
